# Syntactic and semantic stabilization

## Calls to a constrained type parameter

Both compilers reported RAV0103 at `T()` in a generic factory even with
`where T: new()`. Identifier binding already returned a type expression.
Invocation dispatch handled only named types and repeated name lookup.
It now recognizes the type parameter after ordinary callee resolution,
checks the same guarantee as generic argument validation, and asks the
target for an activation method. Tests exercise method and enclosing-type
parameters, fresh references, primitive values, explicit struct constructors,
and rejected calls. See [runtime contracts](../runtime-contracts.md).

## Completion inside names and across blocks

With `|` marking the caret, the C# provider missed `self` at `se|wrong`
and `finish` at `goto fi|wrong`. Both providers now filter by the part
before the caret and replace the entire identifier. With no identifier
they insert at the caret.

A jump inside an inner block also missed a forward label in the outer
body. Completion now shares the binder's label traversal, starting at
the enclosing function-like body and skipping nested functions. It
escapes keyword names on insertion. The shared `CompletionProviderTests`
exercise these paths through the provider, including a nested function
and an escaped label.

## Property patterns and target-typed completion

With the caret after `Si` in `Item.Siwrong: _`, the C# completion service
omitted `Size`. Both implementations now use the prefix before the caret
and replace the full active segment. They walk the existing path directly
without copying it into an immutable array. An inferred nested pattern
starts at the enclosing member's type, following the same getter access
rules as the dotted form.

Assignment targets can refer to a property in a different syntax tree.
The declaring tree owns the annotation query. A shared two-file test
checks that `value.Day = .Fr` offers `Friday` for a `System.DayOfWeek`
property. Other tests cover enum initializers, attribute arguments and
null literal suggestions.

## Qualified alias completion

With the caret after `Ab` in `alias Area = System.Math.Abwrong`, the
C# completion service returned no `Abs` suggestion. The alias path filtered
on the entire identifier. Both implementations now use the same prefix
and replacement rules for qualified aliases and imports. Member eligibility
still depends on the directive. The shared tests cover overload deduplication,
the alias equals sign, missing receivers, root and qualified names, and
the cursor position for a nested type.

## Qualified names during completion

The Raven import path offered members for `import System<int>.` and
`import System.Environment<int>.`. It tried a namespace before checking
type arguments and a type by name after the exact arity lookup failed.
The import and contextual paths now share qualified lookup. Explicit type
arguments require a named type with matching arity. This affects editor
suggestions only.

For ordinary access, a parameter named `Counter` hides the type `Counter`.
Type parameter recovery inside `Host<T>.Run<U>` searches for `T` on
the containing type after finding no match on the method.

## Receiver scope during completion

In `if flag { let hidden = "text" }` followed by `hidden.Le` outside
the block, completion offered `Length`. A recovery path searched every
descendant of the enclosing block for the latest matching declaration,
including declarations from nested scopes.

Both implementations use the semantic model's visible values and the
contextual binder. This removes the unscoped scan and the duplicate
pattern and loop lookup in the completion provider. The regression tests
check the editor-facing service and the shared receiver code, including
a reference before a declaration and valid loop and pattern receivers.

## File-local extension completion

Both implementations suggested a public method from a `fileprivate`
extension in a different file. Extension lookup can return candidates
whose declaring container is file-local. Checking the member alone
therefore admitted the method. The completion filter now asks the
requesting binder to check the file-local container before inserting
a suggestion. This covers extension methods and properties. The change
is confined to completion. The shared tests exercise both sides of
the file boundary using two named syntax trees.

## Conditional expressions with an early exit

While porting pipe completion, an `if let` initializer that selected a
parameter type or returned `false` produced RAV1503. Both binders treated
the type of the enclosing function's return value as a branch result.
The smaller `if flag { "a" } else { return false }` reproduced it.

Binding now uses the same abrupt-exit check as match arms. A branch that
cannot supply a value contributes neither a sibling target for an empty
collection nor a conversion to the conditional result. When exactly one
branch can complete, the bound node keeps that branch's type even when a
rewriter rebuilds the node. The compiler still checks the returned value
against the enclosing function. This rule belongs to shared binding on
both targets. The throwing example applies to runtimes supporting exceptions.

## Interface constructor lookup

Early invocation lookup and full binding each had a separate path that
could create a public parameterless constructor on a source interface.
Constructing the candidate registered it on the symbol, so later queries
observed a member that was never declared.

Both paths now call one helper that excludes interfaces and reuses the
default constructor pass’s check for primary and explicit constructors.
The shared regression checks
that `Foo()` on an interface has no constructor candidates, leaves
`InstanceConstructors` empty and still produces RAV0611, whether diagnostics
run before or after lookup.

## Explicit type arguments on unqualified calls

Early lookup searched for functions before trying constructor shorthand
only when the callee was a plain identifier. With a generic name such as
`Pick<int>`, the query could find a lexical method group and stop without
returning any candidates. Full binding could already resolve the call.

Available lookup now searches the same scopes for both forms. An explicit
type argument list selects functions of matching generic arity. Lookup
constructs each matching method using the resolved arguments and keeps
distinct scoped declarations. A plain identifier still uses the original
candidate list. These queries leave full overload resolution and constraint
diagnostics to the binder.

The `AvailableFunction_ConstructsExplicitGenericCalls` cases in
`CallbackOverloadInferenceTests` check local and top-level functions
alongside a non-generic overload, before and after declaration setup.

## Function identity in invocation queries

A local function and a top-level function can have the same containing
type, metadata name and parameter types. When the binder reports both
as candidates for an ambiguous call, reducing that set by the emitted
signature can leave only one method. A subsequent type query could then
cache that method's return type even though binding reported RAV0121.

Function lookup already compares symbols by declaration identity.
Invocation queries now reuse that list for simple names and preserve
the binder's ambiguous method candidates when reading the symbol cache.
If the candidates disagree on the return type, available type lookup
leaves it unresolved. The binding rules for function scopes are unchanged.

The `AvailableFunction_PreservesDistinctScopedDeclarations` cases in
`CallbackOverloadInferenceTests` exercise lookup with and without prior
source declarations and repeat it after diagnostics.

## Callback overloads before full binding

For a callback receiving an `int`, early queries used to take the first
compatible overload. Declaring `Select(long) -> bool` before
`Select(int) -> string` could therefore give an inferred local the type
`bool` even though full binding selected the overload returning `string`.

Method groups and calls inside expression-bodied callbacks now use the
same conversion scoring as other available invocation queries. An exact
input beats a widening conversion. If the best scores tie and the return
types differ, the query leaves the callback result open. Pipe type lookup
also defers to full binding when the highest-ranked result still contains
a type parameter. This prevents a provisional `T` from entering the type
cache. Full overload resolution is unchanged.

The `AvailableCallback` cases in `CallbackOverloadInferenceTests` exercise
both declaration orders, both callback forms, and conflicting results.

## Inferring extension type arguments from positional arguments

For an extension on `int` declaring `func Echo<T>(value: T) -> T`, the
receiver supplies no information about `T`. Early lookup considered the
receiver and callback results but skipped ordinary arguments. It could
therefore return an open method for `input.Echo("hello")` or discard the
candidate entirely for `5 |> Echo("hello")`. Full binding inferred `string`
in both cases.

Both implementations now match the first written argument to the
parameter after the receiver. They apply the resulting substitutions
before inferring callback results. This positional pass skips named
arguments and leaves full overload resolution to the binder. The
`AvailableExtension_InfersGenericResultFromWrittenArgument` cases check
parameter and result types for member and pipe calls.

## Optional arguments in pipe queries

For a call such as `5 |> Pick()`, the piped value fills the receiver
parameter. Available candidate lookup previously required exactly one
parameter in this example, so it missed `Pick(amount: int = 1)` on an
extension for `int`. Both implementations now check the remaining
parameters for defaults. They leave expanded variadic arguments to full
binding.

Candidate ordering and selection share a score. If the argument and
receiver matches are otherwise equivalent, a method accepting the
supplied arguments without defaults ranks first. Lookup still avoids
forcing compilation-wide source declaration completion. A source
extension may therefore be unavailable until declarations are ready.
The `AvailablePipe` cases in `CallbackOverloadInferenceTests` cover this
boundary, explicit and omitted arguments, and competing arities.

## Return types before full overload resolution

When overloads tie, the semantic model can still report a return type if
the best candidates agree. Comparing only the metadata name and type
arguments incorrectly treated `Left.Item` and `Right.Item` as equivalent.
Both implementations now compare the containing namespace and enclosing
type as well. If the best candidates disagree, the query leaves the type
unresolved.

A tie between weaker candidates no longer ends scoring early. A later
exact match can determine the result without a fallback query. This
affects available type information only. Full overload resolution is
unchanged. The `AvailableReturnType` cases in `CallbackOverloadInferenceTests`
cover distinct namespaces and both declaration orders for an exact match.

## Propagation queries on user-defined unions

The semantic model can inspect a union before binding its enclosing body.
A user-defined union named `Result` or `Optional` may have cases with
several fields. Selecting a single parameter with `SingleOrDefault` threw
during propagation type lookup and failure queries used by inlay hints.

Both implementations now inspect the case parameters before returning a
payload. A success case requires exactly one field. A result failure can
have zero or one. Extra fields leave the query unresolved. This check
does not change union declarations or the binding rules for propagation.
The `AvailableCarrier` tests in `SemanticModelCachingTests` cover these
queries without requiring a bound function body.

## Union cardinality after macro replacement (2026-12-20)

The diagnostic pass used the expanded variant count with the original
declaration form. A one-case replacement could be rejected while a
single-type parenthesized replacement passed. Both compilers now use the
registered replacement to select the minimum and the authored syntax for
the diagnostic location. An incomplete declaration pass still defers a
macro-dependent count.

The indexer and union checks share one syntax traversal. Checking for an
earlier partial declaration avoids sorting and materializing the parts.
`AttachedUnionMacro_ValidatesEffectiveForm` covers both replacement
directions. `PartialUnionInOneTree_ReportsCardinalityOnFirstPart` checks
the location when the second declaration is queried first.

## Union macro expansion and diagnostics (2026-12-20)

Union binding applied the replacement base list but kept the original
body. Introduced cases were skipped, and nested union macros could move
members into the enclosing type before the union binder ran. The union
binder now owns expansion of the body and its introduced members. The
enclosing type processes only peer declarations. When the body is unchanged,
binding retains the original syntax to preserve case identity.

Diagnostics follow the effective members. This avoids looking up attributes
on removed cases and catches errors in introduced methods. The attached
union tests in `MacroReferenceTests` cover namespace and nested declarations,
replacement and introduction, and a missing name in a generated method.
The standard Error macro tests check case identity after adding an interface.

## Union property accessors (2026-12-20)

Union property validation checked whether every accessor lacked a body.
This missed a single automatic getter or setter paired with a computed
accessor. Both compilers now report `RAV2115` for either combination.
Member binding relies on source symbol construction to register the
property and its accessors once, then caches their binders for subsequent
queries.

`UnionSemanticTests` checks both mixed forms and the identity of computed
properties and their accessors with diagnostics requested first or last.

## Union case deconstruction (2026-12-20)

Constructing a method symbol registers it on the case immediately. Checking
the output count after creating the method left an empty `Deconstruct()`
on cases with only by-reference inputs. Both implementations count stored
inputs while creating properties, then build the outputs in declaration
order without searching the case members again.

`UnionCaseDeconstruct_RequiresStoredPayload` covers by-reference and empty
cases. `UnionCaseDeconstruct_SkipsByRefInputsAndAssignsLaterPayload` checks
a stored payload following a by-reference input.

## Generic case payload projection (2026-12-20)

Case binding previously traversed named type arguments, which missed
neoCLR structural tuples and functions. On .NET a reconstructed tuple could
still point at the enclosing union parameters. Case binding now discovers
parameters in logical element and signature order and uses the semantic
model’s shared substitution logic to rebuild the payload. Named types
allocate replacement arguments only after the first change.

The `GenericUnionCaseProjectsNestedParameters` tests in `UnionSemanticTests`
check parameter ownership, ordering, reuse and tuple names. The neoCLR
tests bind with host references and do not execute native code.

## Parenthesized partial union payloads (2026-12-20)

The first declaration populated the payload fields and prevented all later
parts from contributing alternatives. Simply appending on every visit
duplicated members during subsequent binding passes. Both implementations
now check the syntax tree and span of existing payload references before
registering a member list. They retain nullability across parts and synthesize
shared members after registering authored members.

`UnionSemanticTests` covers both file orders, both first-query orders and
two declarations in one tree. The tests check variant order, payloads,
constructors, accessors and extraction overloads.

## Partial union identity and synthesis (2026-12-20)

Nested unions previously acquired a new symbol for each part. Namespace
unions shared a symbol but created a discriminator for every declaration.
Both paths now merge by container, name, carrier kind and arity. Each part
binds its own base list and constraints against the shared symbol.

`UnionSemanticTests.PartialUnionPartsShareCarrier` checks both query orders,
nested and namespace scope, generic value and reference carriers, case
ordinals and the single discriminator. `PartialUnionOverrideSuppressesSynthesisAcrossFiles`
checks that an override in either file suppresses synthesis. Generated
formatters have no declaring syntax references so the portable backend
and bound tree printer recognize them as synthesized.

## Partial type compatibility (2026-12-20)

The generic parameter lookup omitted interfaces, so matching parts reported
RAV0603. Modifier validation rejected `partial` on unions despite the existing
union merge logic. Both implementations now use the same checks for parameter
names, accessibility and file scope across nominal types and unions.

The struct check used to scan all declarations twice for each new part. Once
a mismatch appeared it also flagged later matching parts. Comparing each part
with the primary declaration limits the diagnostic to the conflicting part.
The shared `PartialTypeTests.PartialCompatibility` cases cover matching and
mismatched generic interfaces and unions, plus three-part structs with a
single conflicting `ref` or `readonly` modifier.

A parity run exposed different primary declarations across processes.
The declaration pass enumerated a concurrent dictionary whose snapshot
had no source order guarantee. The model store now publishes a snapshot
in compilation order after bulk creation. `SemanticModelStoreTests` checks
reverse lookup, duplicate trees, concurrent setup and retry after failure.

## First lookup inside a nested interface (2026-12-20)

The first declaration pass registered a nested interface but skipped its
member types. A second visit could mask the omission. Both semantic models
now visit members of new, merged and reused interfaces. The shared test
`SourceDeclarationLookupTests.NestedInterfaceRegistersMemberTypesOnFirstPass`
checks that `Outer.Contract<T>.Item` is registered before completion and
retains its identity afterward for both class and interface containers.

## Enum declaration identity (2026-12-20)

Member queries returned null even after diagnostics had populated the enum.
Both semantic models now complete source declarations and look up the field
on the registered enum by name, syntax tree and span. The shared regression
`SourceDeclarationLookupTests.EnumMemberKeepsDeclarationIdentity` checks
nested and namespace-level declarations in both query orders.

## Delegate parameter ownership (2026-12-20)

Early parameter lookup skipped delegate signatures and could construct a
provisional symbol owned by the enclosing type or global namespace. The
semantic model now finds the registered delegate and matches the parameter
on its `Invoke` method by syntax tree and span. The shared regression
`SourceDeclarationLookupTests.DelegateParameterUsesInvokeSymbol` checks
generic parameter types, by-reference parameters and symbol identity for
nested and namespace-level delegates in both query orders.

## Extension method receiver and type parameter offsets (2026-12-20)

The method symbol includes receiver type parameters before its own declared
type parameters. Early queries used the syntax ordinal directly and could
return a receiver type parameter instead. Method recovery also missed the
extra value parameter on instance extensions. The shared
`SourceDeclarationLookupTests.OrdinaryExtensionMethod*` cases cover both
static and instance methods, including queries before and after diagnostics.
These are semantic model corrections with no metadata layout changes.

## Generic extension operator parameter identity (2026-12-20)

Operator and conversion declarations have no explicit method type parameter
list, but their symbols include the extension’s receiver type parameters.
Recovery assumed zero arity and could synthesize a parameter owned by the
global namespace or lose the method after a parameter query. Both compilers
now account for the receiver parameters in the same declaration lookup
used by method and parameter queries. The shared regression
`SourceDeclarationLookupTests.GenericExtensionParametersBelongToDeclaredMethod`
covers both query orders for an operator and a conversion.

## Static initializer body ownership (2026-12-20)

Early body binding looked for `.ctor` even for a `static init` declaration.
With both initializers present, the declaration returned the static symbol
while the body reported the instance constructor. The semantic model now
prefers the registered symbol and restricts recovery to the appropriate
constructor name. `SourceDeclarationLookupTests.InitializerBodyRetainsItsConstructor`
checks both recursive lookup and recovery from the type binder. This changes
shared symbol lookup without changing either target’s metadata format.

## Escaped names in on-demand declarations (2026-12-20)

Early namespace lookup appended the source spelling of each nested name to
its parent. This could register a type under a different namespace from the
one in the declaration index. Both compilers now use the index’s name helper
for types and namespace functions. File-scoped names still reset the path.
`SourceDeclarationLookupTests.ColdDeclarationUsesNestedNamespace` checks
both escape forms and type identity across diagnostics.

## Null patterns on annotated generic references (2026-12-20)

The declared-symbol lookup port exposed unverifiable .NET code in
`fallback ??= candidate` for `T?` constrained to a class and an interface.
The nullable annotation hid the type parameter from the emitter. ILVerify
also rejected the reduced `value is null` case. Null-pattern emission now
checks the resolved CLI type to identify generic slots.

`GenericConstraintConversionTests` verifies the generated assembly and
executes both null and non-null inputs, including zero in a nullable
value type. The neoCLR portable backend uses a separate reference null
test. It does not emit this CLI comparison.

## Macro replacement identity (2026-12-20)

Syntax equality alone conflated repeated children of the same parent and
nodes from separate trees built over one green root. Both semantic models
now key replacement and containing-type mappings by owner, green node and
position. An attached node uses its syntax tree as the owner. Detached
syntax keeps the node as its owner so that its parent context still matters.
General syntax equality is unchanged.

Two shared `MacroExpansionContractTests` reproduced the collisions. One
pairs three occurrences with two replacements and leaves the third unmapped.
The other checks that a second tree cannot see the first tree’s mappings.

## Escaped modules in the neoCLR source core (2026-12-20)

The deferred value pass used the source spelling of a module name after the
type pass had registered its logical name. This created a second namespace
even for a module containing only a class. Both implementations now use
the same namespace resolution helpers for both passes. File-scoped names
are absolute and block-scoped names are qualified by the parent.

`SourceDeclarationLookupTests.NeoClrSourceCoreReusesEscapedModule` checks
that the logical namespace exists and that the escaped spelling does not
introduce another namespace. Both file-scoped and block-scoped cases failed
before the fix.

## neoCLR async provider identity (2026-12-20)

With `SourceTasks` defining the runtime names and `OtherTasks` selected
as the async library, `GetSpecialType` returned an error while ordinary
metadata lookup found the local task. Both query orders reproduced the
mismatch. The C# and Raven metadata policies now recognize the runtime
names of all three async contracts when an owner is configured. The
existing special-type resolver decides which declarations qualify.

`MetadataTypeLookupTests` checks each selected symbol and missing-provider
result. `NeoClrProfileTests` compares the two public APIs against source
declarations, including the case where the source is the selected owner.

## Constant conversion without a semantic model (2026-12-20)

A global binder can resolve symbols without an associated syntax tree.
When a numeric conversion needed the overflow context, the compilation
adapter checked for an absent binder but dereferenced its missing semantic
model. Both compilers now pass absent syntax to the shared checked-context
lookup. This uses the language’s checked default for constants. A binder
with syntax still honors the nearest explicit overflow context.

`ConstantArgumentConversionTests` checks both target configurations with
and without a global binder. Converting a long constant to int and then
byte succeeds for 42. The value 4294967296 would become zero if the
first conversion wrapped. The checked default rejects that conversion.
`ExpressionConversionContractTests` also verifies that destination
normalization is reserved for integer sources other than int that can
qualify for an enum conversion.

## Recover malformed parameter lists without losing source (2026-12-20)

After accepting a separator, the parser could discard a token and resume
with another separator in the parameter slot. Indexed lookup then returned
null and method signature binding crashed in `GetParameterName`. A semantic
query inside a callback exposed this when the enclosing declaration used
`handler: func (Request) -> unit` instead of `handler: (Request) -> unit`.

Both statement and type declaration parsers keep the missing parameter
and attach the unexpected token as skipped trivia to its missing name.
The same recovery applies to bracketed indexer parameters. This preserves
the source, advances the parser and keeps indexed and enumerated parameter
positions aligned. The malformed input still receives syntax diagnostics.

## Lambda parameter shadowing and captures (2026-12-20)

A lambda that declared an integer local named after a string parameter
could report `RAV0168` and still bind a later return to the parameter,
producing a spurious `RAV1503`. Symbol and type queries could disagree.
The lambda and top-level binders now check the reference position before
selecting an active local. Semantic queries respect declaration order
even when a later reference is queried first.

`FunctionExpressionCapturedVariablesTests` checks symbols and types before
and after diagnostics and verifies that repeated reads of an enclosing
parameter produce one capture. The old capture fixture used the reserved
word `base` and accepted an empty capture list on invalid input.
`NestedLambdaActivationTests` verifies the returned value on .NET.

## Function parameter ownership (2026-12-20)

When the function binder completed a local function signature it passed
the enclosing type’s parent as the parameter owner. A function inside
`C.D` therefore reported `D` as its containing type but exposed `C` on
its parameters. At top level the parameter could lose its type owner
entirely.

In both implementations the parameter’s `ContainingSymbol` is the declaring
method. Its `ContainingType` and `ContainingNamespace` agree with that
method. The same parameter instance is available through the method’s
parameter list and `SemanticModel.GetDeclaredSymbol`, regardless of whether
diagnostics have run.

## Top-level parameter shadowing (2026-12-20)

After `let args = 42`, a type query could return `int` while a symbol query
returned the implicit `string[]` parameter. Diagnostic binding could also
report a spurious conversion error on `let result: int = args`. Both
top-level binders now check the active local before returning a matching
parameter. Identifier and member receiver lookups compare the local’s
declaration position with the use site because incremental queries can
register a later declaration first. The shared block lookup handles other
names, including namespace and global members. Existing command-line parameter visibility before the
declaration and the shadowing warning are preserved.

## Async warning descriptions (2026-12-20)

Top-level and local functions can both have ordinary method symbols.
`RAV2706` now uses the declaring syntax to distinguish them from methods.
Accessor warnings name the property or identify an indexer, and lambda
warnings omit the generated method name. The binder reads the declaration
once for the description and keyword location. A missing keyword falls
back to the declaration span. The conditions for issuing the warning,
including iterator handling, are unchanged.

## Parameter defaults before diagnostic collection (2026-12-20)

A first `GetTypeInfo` query on `.Ready` or `default` could return an error
type even though the same query after diagnostics returned the declared enum.
The incremental search for the parent binder skipped the parameter’s
`EqualsValueClauseSyntax`. Both implementations now stop at that clause so
the binder factory supplies `ParameterDefaultValueBinder` during either
query order. Other initializers keep their existing scopes.

The binder uses the parameter’s declared type, unwrapping a by-reference
annotation for the value expression. If the enclosing binder has no symbol,
the compilation assembly provides the fallback owner. Signature binding
still validates constants and conversions.

## Constructor delegation across partial declarations (2026-12-20)

The first semantic model queried could miss `RAV0376` because its traversal
stopped at an unbound constructor in another file. Each model now binds its
initializers before following delegation edges. When a chain crosses files,
the other model binds its initializers without starting a second traversal.
Each model reports only the cycle members declared in its own tree. A path
index distinguishes those members from constructors that lead into the cycle
and lets subsequent walks stop at previously visited constructors.

## Constructor initializer accessibility (2026-12-20)

An explicit or primary base call could select a private constructor even
when a protected overload was applicable. On .NET the call then threw
`MethodAccessException`. Both binders now use `ConstructorCandidateLookup`
for argument target typing and overload resolution. They check the selected
constructor before conversion. If no visible candidate applies, they retry
the original group only to diagnose an inaccessible match with `RAV0500`.
A same-type `self(...)` call retains access to private constructors.

The check belongs to shared binding. The tests exercise .NET execution,
neoCLR diagnostics and the location of errors on initializer arguments.

## Reference-constrained generic captures (2026-12-20)

The ported member lookup uses `let candidate: TSymbol = member else { ... }`
with a class constraint. In the .NET expression emitter, a runtime type
test leaves an object reference on the stack. A generic local requires a
value of the actual type parameter even with that constraint. Convert the
successful test result before storing it. Null and mismatched inputs still
take the failure branch. The portable pattern plan already separates the
test and conversion. No pattern syntax or native neoCLR policy changed.

## Sequence segment widths (2026-12-15)

The original binder parsed segment text as decimal and substituted zero
on failure. A fixed array pattern with `..0x2` or `..2147483648` produced
a misleading length mismatch. Adding a normal element or a second fixed
segment after `..2147483647` threw OverflowException in the width sum.

Both binders now consume the integer token value and check each addition
against the remaining Int32 range. They report RAV2001 on the offending
element and continue binding the children with a safe recovery width.
An invalid layout skips the secondary fixed-length mismatch. Valid fixed
arrays preserve known slice sizes, including an empty middle rest.

## Sequence member resolution (2026-12-15)

Matching looked for Count alone and accepted private or static accessors.
Deconstruction accepted either Length or Count, and emission performed
another lookup with its own preference for interfaces on value types.
Two valid Length-only patterns failed on the original compiler, and three
invalid patterns with private or static getters missed RAV2102.

Binding and .NET emission now share a single lookup policy. A complete
direct shape takes precedence, followed by implemented interfaces.
Within a shape, prefer Length to Count. Both the size and indexer getters
must be public instance members. Interface inputs can still combine
members inherited from different interfaces. The .NET emitter reuses
the selected members when materializing a deconstruction input.

## Dictionary pattern key equality (2026-12-15)

Both binding paths used a linear search over earlier keys and recursively
stripped conversions. The original implementation missed the equal keys
`1 + 1` and `2` in a dictionary with long keys. It also rejected two uses
of `1` when a user-defined conversion constructs a fresh key each time.
All three cases failed in the C# source tests before extraction.

The shared pattern binder uses the built-in constant evaluator after key
binding. Boxing and reference conversions preserve the constant value.
User-defined conversions and unknown runtime values do not take part in
the duplicate check. Each repeated constant reports RAV1615 on its own
key syntax. This check does not model a runtime dictionary comparer.
The grammar and the target-specific choice of dictionary representation
are unchanged.

## Deconstruction arity in match coverage (2026-12-15)

A recovered deconstruction may have a different number of arguments from
the selected method. The shared extension-method fixture reproduced an
IndexOutOfRangeException for zero arguments and a false exhaustive result
for two when the method has one output. Both evaluators check the count
after excluding the extension receiver and before indexing any argument.
The one-output, one-argument case still proves full coverage.

### Mutable storage after coalescing assignment

The apparent conflict between RAV0402 and RAV0403 in the diagnostic
reporter was a misinterpretation. Coalescing assignment writes the
location conditionally and yields unit. A mutable local retains its
declared nullable type. Direct access still produces RAV0402, while
postfix suppression permits access and reports RAV0403 on the suppressed
expression. The warning records an assertion, not a redundant assertion.
The reporter binds a non-null local instead. See the
[nullable storage rules](../../lang/spec/type-system.md#handling-a-nullable-value).

## Struct union state at loop exits (2026-12-15)

The original flow pass skipped BoundLoopStatement. Three tests on 29cfaf216
showed that a default assignment before a break could escape both call and
return checks, and that assigning an active variant could still leave
spurious diagnostics. A conditional break must retain the state at that
exit even if a later statement overwrites the local.

Both implementations now track the set of locals that might contain an
inactive carrier. A join takes the union of reachable sets. Breaks contribute
to loop exits, while continues and normal completion feed the next iteration
until its entry set stops growing. Only while and for include a path that
skips the body. A transfer through a finally block uses the state after
cleanup. The same analysis informs defensive catch-all diagnostics.
This is a local check. It does not model arbitrary side effects, aliases
or precise exception throw sites.

## Nested dictionary value patterns (2026-12-15)

The binder supplied the dictionary value type when binding each entry,
but match validation skipped the resulting dictionary node. A dictionary
of integers therefore accepted both a string type pattern and a null
pattern without RAV2102. Both regressions reproduced on 02e880b51.

Validate each nested pattern against the value type and use its own
syntax for the diagnostic. Skip this step if dictionary lookup failed
and the value type is unknown. An explicit reference conversion still
allows an open type to match a more specific runtime type.

## Shadowed match locals (2026-12-15)

`MatchArmsRestoreShadowedLocal` reproduced two RAV0103 errors per syntax
form before the fix. A pattern capture replaced the outer entry and the
old depth-based cleanup deleted the name. An exception during binding
could also leave the arm's depth and captures active.

Use the same block scope as a pattern branch. Bind the pattern, guard and
value within it and restore the preceding scope in a finally block before
validating all arms. The shared binder fixture cancels at each stage.
The semantic tests check the identity of the capture and the outer local
for statements and both expression spellings.

## Configured iteration member validation (2026-12-15)

The configured protocol checked getter accessibility alone and indexed
the first type argument without verifying that the constructed iterable
supplied one. Both binders now reject an inaccessible property even when
the getter is accessible, and reject malformed element lists before
constructing the cursor. The host reports the existing RAVT001 diagnostic.

`ConfiguredIterationRequiresUniqueAccessibleMembers` exercises both
failures, renamed sync and async members, ambiguous acquisition and
advancement, and inherited cleanup. The default .NET pattern lookup
remains independent of this configured protocol.

## Async enumerator overload order (2026-12-15)

The .NET pattern lookup took the first callable factory. With the optional
overload declared first, the loop in `AwaitForFactoryDefaultTests` returned
42 instead of 8. Both binders now check valid parameterless factories first
and bind defaults only for the selected overload. This applies within each
lookup source and leaves configured runtime acquisition unchanged.

Keep both declaration orders in the runtime test. The shared binder fixture
also checks the fallback with a required parameter, an explicit default and
an optional metadata parameter without a constant.

## Enumerator member accessibility (2026-12-15)

Six reduced .NET cases bound loops whose advance method was private or
generic, or whose Current was private. Both binder implementations now
require an accessible instance getter and a callable, non-generic,
parameterless advance method. Async advancement must await to Boolean.
When the advance method is inherited, the concrete cursor's typed getter
remains preferred. Lookup walks members directly and checks disposal on
the cursor and its interfaces without building a concatenated sequence.

The selected runtime contract already checks callable members and retains
its own acquisition, advancement and disposal rules. No metadata format or
native iteration protocol changed.

## Decimal range steps in .NET emission (2026-12-15)

The intermittent missing decimal output was reproducible in a combined
test run. ILVerify reported an invalid comparison between a Decimal and
an Int32 in a program with a runtime step. The .NET statement emitter now
uses the existing type-aware direction comparisons. A zero step falls
through both and exits without visiting the body. The separate portable
integer lowering and state-machine loops do not emit this comparison.
The Raven port has no direct statement emitter yet.

## Constant range steps (2026-12-15)

RAV2604 previously checked only a literal node. The .NET bootstrap compiler
accepted `by (0)`, `by 2 - 2` and `by Zero` for a zero-valued constant.
Both binders now check the converted literal directly or ask the existing
constant evaluator about a nonliteral step. The diagnostic covers the step
expression. Runtime-dependent steps receive no new compile-time restriction.

ForStatementSemanticTests covers all three failures and a nonzero expression.
The isolated binder tests use parenthesized steps with a syntax evaluator.
The full compiler tests exercise arithmetic and constant references through
the bound numeric evaluator.

## Pattern loop storage and source lookup (2026-12-15)

A pattern loop registered its temporary element as a source local named
`__forPattern0`. Accessing an outer string's `Length` then failed with
RAV0103 because the binder selected the tuple element instead. Both binders
now use an implicitly declared local outside the source lookup table.
ForStatementSemanticTests checks resolution of the original string and
StatementDeclarationBindingTests checks that only captures enter lookup.

## Pattern binding cleanup (2026-12-15)

An interrupted pattern could leave provisional locals visible during later
binding. Discarded conditionals and guarded declarations now unwind the
pattern scope even when binding stops during capture creation. Guarded
declarations also check inline binding keyword conflicts once, avoiding a
second syntax walk and duplicate RAV1613 reports. Shared binder tests exercise
cancellation and retry, scope restoration, RAV1613 and RAV1616.

## Iterator element conversions (2026-12-15)

Direct yield statements and expressions lost constant and collection context,
rejecting representable byte constants and inferring lists for array elements.
Both binders now supply the iterator element type and reuse value conversion.
Delegation checks the source element type directly, avoiding a synthetic local
in the caller's scope. Regression tests cover runtime values, out-of-range
constants, nonconstant integers, async preference and scope preservation.

## Bare return expressions and iterator classification (2026-12-15)

A bare `return` expression used to classify a sequence-returning method
as an iterator by signature alone. In a function with `input ?? return`
followed by `return [text.Length]`, that suppressed the missing-value
diagnostic and raised RAV2711 on the valid sequence return.

Both return forms now check the enclosing callable for a yield before
marking the iterator. A nested function's yield does not count. The binder
remembers a body found to contain no yield, avoiding another full walk for
later returns in that body. Two compiler regressions require RAV1503 at
the bare return and no errors on the valid sequence return.

## Handler guards and exception types (2026-12-15)

The C# compiler accepted an integer as the guard in both `catch when count`
and `catch (System.Exception ex) when count`. Passing a Boolean target to
expression binding did not check the resulting type. Both implementations
now bind the guard as a Boolean condition, including its conversion, and
report RAV1503 at an incompatible guard.

A typed catch matches by type identity or inheritance. An implicit
conversion available at a `throw` site does not change the runtime type
that a handler can catch. The handler scope now covers the pattern, filter
and body, with cleanup on cancellation. Rethrow lookup stops at a nested
function, accessor or finally boundary.

The exception type comes from the target's special-type contract.
A cleanup-only statement does not request exception or filter types.
This keeps the shared binder usable for planned neoCLR cleanup without
enabling native handlers or changing the CLI bridge.

## Conditional pattern scopes (2026-12-15)

Three compiler regressions showed that an `if let` capture could resolve in
`else` and after the conditional, and a `while let` capture could resolve
after the loop. The old binder saved the previous lookup after binding the
pattern had already overwritten it. Both implementations now open the scope
before binding the pattern and restore it in `finally`. Without an outer
binding, a later reference reports RAV0103 at the use. Shadowing an outer
local preserves RAV0168.

The shared fixture checks cancellation during pattern creation and during
body binding, retry on the same binder, and preservation of the outer
symbol's identity. The compiler tests also check diagnostic locations on
unbound references. The scope change applies to the shared statement rules
and introduces no target-specific policy.

## Labels and resource lifetimes (2026-12-15)

Two local-function regressions reproduced in the C# compiler. An inner
`goto outer` could reach a label in the enclosing function, and an inner label
with the same spelling lost to the outer declaration. Label discovery now
stops at nested bodies. A resolved jump records the target syntax directly,
keyed by the jump's tree and span. `GetLabelTarget` no longer falls back to
a file-wide search by name when binding fails.

Both binders distinguish a jump out of an explicit `use … in` body from
one after cleanup has completed. They also recognize labeled resources
and reject jumps into an explicit lifetime under the exception-free
disposal contract. The binder consults that contract independently of
the target name.

## Nested resource scopes (2026-12-15)

A resource declared in `use item = Open() in { ... }` used to inherit the
enclosing block's declaration key. A runtime regression that reused an outer
`item` failed before emission with RAV0167. Both binders now key the
resource to the explicit body, just like its other locals. A second
declaration directly inside that body still reports RAV0167.

Block exit restores previous local, type and overload bindings and removes
the block's pending resources even if binding is cancelled. Shared tests
cover cancellation and retry, scoped type and function visibility, resource
ownership and same-scope duplicates. The .NET runtime test records cleanup
in reverse acquisition order and reads the outer local after the block.

## Discards in local declarations (2026-12-15)

The first declarator used to decide the entire group's behavior. A leading
discard skipped later initializers and caused RAV0103 on references to their
names. Repeated trailing discards could declare duplicate locals (RAV0167).
Both binders now seed only named locals and bind mixed groups in source order
without introducing another lexical scope. Restoring a cached group restores
only its named locals.

Annotated discards previously bound the expression without a target and
checked only its resulting type. This rejected an empty array literal with
RAV2024 and an in-range byte constant with RAV1504. Both binders now reuse
named-local initializer conversion for annotated discards. Untyped discards
still evaluate the expression without requiring a storage type. No discard
registers a local or a resource for disposal.

## Constant local queries before diagnostics (2026-12-15)

Shallow binding could publish a typed constant before evaluating its
initializer. Asking for the symbol of `const answer: int = 40 + 2` before
diagnostics then returned a null constant value. Both shallow binders now
reuse existing declarations but defer new constants to full binding, even
when an explicit annotation supplies their type. This keeps initializer
evaluation out of queries that disallow binding fallback.

Shared tests check deferral during seeding and regular lookup. Compiler
tests query the constant or a subsequent reference before diagnostics and
check the evaluated value.

## Local references covering the whole declarator (2026-12-15)

A source local retains the syntax reference for its whole declarator.
Function values and some other producers use only the identifier span.
Registering the former and querying by identifier failed in both binders.
Both forms now use the same declaration slot while preserving the original
syntax reference. The shared regression creates a real source local, reads
its declaration, then replays it with an identifier-backed replacement and
checks the version and scope.

## Block-local declaration identity (2026-12-15)

A block can see two syntax trees with identical paths and declaration
spans. The former replacement code also used semantic symbol equality,
which can equate those declarations. Against the original C# state,
upgrading the second local replaced the first, and replaying the second
declaration removed the first. Both failures reproduced with the same
shared tests.

The two implementations now index a declaration by tree identity and
identifier span. Name lookup tracks the latest binding and can still
select the binding in a particular lexical scope. An upgrade retains the
declaration slot and advances the state version. Replaying a declaration
refreshes its symbol without advancing the version. Locals without a
syntax reference can be located by object identity. These rules are
local to binder state and leave general symbol equality unchanged.

## Top-level sequence assignment (2026-12-15)

Both compilation-unit parsers consumed the left side of `[a, b] = pair`
as attributes, then diagnosed a missing identifier at the equals sign.
An equals sign after the bracketed prefix now makes the parser rewind
and parse a statement, as it does inside a block. This restores the
[documented deconstruction form](../../lang/spec/pattern-matching.md)
without changing attribute syntax or the language grammar.

The shared compilation-unit tests cover one and two targets and a preceding
local declaration. They check source preservation, diagnostics, the absence
of global attributes and the assignment pattern.

## Typeless script expressions (2026-12-15)

Submission result capture assumed that every bound expression had a type.
A namespace expression has none. A shared binder test reproduced a
`NullReferenceException` with that expression in the final statement.
Both binders now leave a typeless statement intact for diagnostics and
only synthesize a result local for a typed value other than unit or void.

## Script overloads across emitted references (2026-12-15)

A script declaring `pick(List<int>)` and `pick(List<string>)` projected
both declarations to the first method in the emitted assembly. The matcher
only checked the generic argument count. Both implementations now compare
the arguments recursively, including those of generic special types.
Arrays compare rank and element type before the special-type shortcut.
Named types include their containing types and namespaces. Method type
parameters compare by owner kind and ordinal.

A .NET execution regression checks the imported signatures and runs a
continuation that calls the string overload. Shared cases exercise the
same selection against both implementations.

## Virtual base dispatch after suspension (2026-12-15)

The compilation unit binder enumerates `base.LookupSymbols(name)` in an
iterator. Emitting a direct virtual base call in `MoveNext` used the captured
receiver instead of the current method’s receiver. Execution could succeed
while ILVerify reported `ThisMismatch`.

The .NET emitter now places a private nonvirtual forwarding method on the
derived class and reuses it for calls to the same base method. This keeps
the direct call on the original receiver and applies to property accessors
as well. Generic forwarding methods declare their own constrained parameters.
Using a type parameter from the nested iterator in the helper signature
instead produced a stack type mismatch.

The shared lowering preserves the base receiver. The native neoCLR path
encodes direct dispatch through `DirectInstanceCall`. This change is specific
to .NET verification and leaves that path unchanged. Recheck receiver rules
when native state machine support expands.

## Source constraint diagnostics after speculative binding (2026-12-15)

A source constraint reference without type syntax used to leave a hole
in the fixed-capacity builder. Completing the builder could throw, and a
cached failure could refer to the wrong syntax. Both binders preserve
one slot per reference, use an error symbol for a missing type, and
recheck failed type syntax in the reporting declaration's scope. Cached
constraints without syntax references also remain safe to inspect.

## Constructor receiver captured by a deferred lookup (2026-12-15)

The namespace binder initializes a get-only property and creates a lazy
search that uses the same receiver. The .NET emitter loaded the constructor
receiver from the closure when assigning the property's readonly backing
field. ILVerify rejected the assignment in Debug and Release even though
execution returned the right value. Constructors now use their own receiver.
The deferred function still reads its capture. Both configurations passed
execution and verification, along with the ported namespace binder. The
portable backend already distinguishes constructor receivers from captures
of a nested function body. Native neoCLR execution remains unverified.

## Recursive constraint substitution (2026-12-15)

The extension binder kept `T` inside `IEnumerable<T[]>` after inferring
`int`. Independently, both inference implementations left structural union
and intersection constituents unchanged. Five focused regressions reproduced
those failures. The binder now uses the same recursive substitution as
overload resolution. It preserves array shape and tuple names and delegates
composition normalization to the existing symbol factories.

Constraint substitution uses the supplied parameter map and can keep the
original bound when reconstruction fails. Ordinary inference can also match
equivalent parameter owners and propagates reconstruction failures. Both
paths propagate cancellation. A named type reads its arguments once and
copies them only on the first change.

## Nested type resolution diagnostics (2026-12-15)

Five compiler cases reported an unknown name for a known generic type used
without arguments. A nested failure lost the definition that supplied its
arity, and a union wrapper could hide the precise failure. Both binders now
carry the expected count on the issue and skip structural wrappers, including
pointer and union elements, when selecting the first underlying failure.
The diagnostic uses its own source span. A root definition still supplies
the count for issues created without one.

## Nullable coalescing in type diagnostics (2026-12-15)

The Raven binder chooses between two optional arities. The .NET emitter
unwrapped the first value even when the inferred result was still `int?`.
The two paths then disagreed at the stack merge. Keep the original nullable
local on the present path when its type matches the result. The ordinary
non-nullable result still uses the underlying value. The regression executes
both paths and checks fallback calls. ILVerify also accepts the binder slice.
This concerns .NET nullable value types and leaves native optional semantics open.

## Missing arguments on qualified types (2026-12-15)

The live binder accepted `System.Collections.Generic.List` as a type
annotation without arguments. For `Outer.Box` with a nested `Box<T>`,
it recorded an arity mismatch but discarded the definition, causing
diagnostic projection to report an unknown name. Both paths now keep
a unique definition and report RAV0305. Open syntax such as `Box<>`
still selects the definition explicitly. The nested search retains
all exact matches and does not infer a required arity from competing
mismatches.

## Type arity across explicit import scopes (2026-12-15)

With `ImportedScopesOverride`, looking up `Value` in a scope containing
`Value<T>` and another containing `Value` returned an ambiguous result
in both orders. Candidate collection preferred nongeneric matches only
within each scope. The C# and Raven collectors now apply that preference
across scopes in the same pass. They retain generic candidates when
needed for a missing-arguments diagnostic and keep distinct nongeneric
matches for ambiguity reporting.

## Nullable parent in the constraint walk (2026-12-15)

RAV0402 on `parent.Parent` inside a disjunctive type test is intentional.
Unlike C#, Raven [keeps mutable storage nullable](../../lang/spec/type-system.md#handling-a-nullable-value)
even when compatibility narrowing is enabled. Bind a non-null node at
each iteration with `while let node: SyntaxNode = parent` and advance
the nullable cursor from that node. The shared tests cover nested
constraint syntax and a detached intersection with no parent.

## Pointer binding in type expressions (2026-12-15)

A neoCLR semantic regression bound `*()` to a pointer to void in a
declaration and to a pointer to unit in a type expression. The expression
path bypassed the selected runtime's element rule. Both paths now call
the same compilation service. The regression checks element symbol
identity and the selected special type on each target. The .NET default
retains unit. The neoCLR fixture uses the explicit Void unit contract
with host references.

## Nested construction through a non-generic owner (2026-12-15)

The bootstrap binder lost the outer argument in
`Outer<int>.Middle.Inner<string>` because it checked only the immediate
owner's local arguments. A direct binder regression returned a type
parameter where it expected `System_Int32`. Preserve the projected member
when its owner differs from its original definition, even at arity zero.

The live regression checks the entire owner chain and both sides of
`Echo(item: T) -> T` on the inner class. It also binds a call with an
integer argument. Shared construction tests cover substituted owners of
arity zero and one, ordinary normalization, failed arity and the configured
array shape.

## Open generic imports and escaped names (2026-12-15)

The import walkers treated the missing identifiers in `Dictionary<,>` as
an unfinished import. They also overlooked a generic name at the root of
an unqualified directive and included backticks from namespace segments
in metadata keys. Three import regressions reproduced these failures.

Use the terminal name for generic detection, preserve the written arity
and use logical identifier values. Fully omitted arguments select an open
definition. A partially supplied list remains incomplete. The binder and
semantic model now diagnose unknown open types with RAV2021. After
`import System.Func<,>`, `typeof(Func<int, string>)` resolves on .NET.
A bare use of the type as a value reports RAV0120 instead of RAV0103.

## Qualified named-type fallback (2026-12-15)

A direct binder query with no imported scopes found the generic List
definition but returned null for System.String at arity zero. Only positive
arities require a metadata suffix. Namespace fallback now uses the metadata
name and omits the global namespace display string.

Both implementations keep distinct terminal matches from a single scope
for ambiguity reporting. They compare definitions after source shadowing
and metadata selection, so repeated imports of one definition still resolve.
The shared fixtures distinguish assemblies with the same type name and
check that suppressed lookup never requests source completion.

## Nested generic method signatures (2026-12-15)

A .NET runtime test for a return type nested through three generic owners
failed with `MissingMethodException` both before and after the binder scope
port. The CLI normalizer had compared the number of signature arguments to
the innermost type's local arity. It consequently skipped primitive element
normalization for the whole argument list.

Use the constructed symbol's full CLI argument list in both implementations.
The shared metadata regression reproduced the incorrect value-type encodings
on the previous Raven code. The .NET runtime fixture now exercises both a
return type and a parameter with the same nested construction.

## Nested type-parameter scope (2026-12-15)

Before the fix, import overrides with binder precedence replaced an enclosing
type parameter with an explicit substitution in method and declaration
queries. A direct case of a generic sealed hierarchy also captured the
root parameter in a method body. The shared scope walk now collects the
nearest parameter first and stops at direct cases. Block lookup respects
that boundary during fallback. Tests check the diagnostic location and
the identity of parameters declared by a case.

## Predefined and explicit type lookup (2026-12-15)

Two .NET regressions failed before the port. A malformed predefined node threw from the public compilation API, and `System . String` resolved to the error type during overload fallback because the lookup included whitespace. Both implementations now use the same keyword mapping and normalize qualified names through token values. Shared tests also cover the `()` spelling of unit, which had fallen through to the error case.

The fallback builds an exact-size immutable array and transfers its storage. Direct predefined and unit queries in the bootstrap binder bypass scope collection while retaining the final target checks. No parser or language syntax changed.

## Special-type resolution during reference import (2026-12-15)

The live .NET regression queried `System.String` before the core library loaded. With no references imported, creating the error type tried to merge an empty set of namespaces and threw. With another assembly present, the compiler cached the error and returned it even after loading the core library.

Both implementations now allow a provisional error type without an owner and publish special-type cache entries only after setup. The shared tests cover a provisional hit as well as a miss, so an earlier assembly cannot displace the preferred provider. The cache uses a direct lookup on hits and avoids binding a resolver delegate on each request.

## Metadata references after failed setup (2026-12-15)

Both failure points in `CompilationSetupTests.RetryImportsReferencesIntoTheNewSession` returned an assembly from the previous provider before the fix. Reset provisional setup state under the lock in both implementations. The .NET callback reference regression also exercises the compiler's own metadata loader and checks assembly identity after retry.

## Public metadata-name queries during reference import (2026-12-15)

A .NET semantic provider calling `GetTypeByMetadataName("System.String")`
during import reached the uninitialized source module and threw. The
lookup now inspects loaded references until source symbols are available.
A regression verifies that a later lookup returns the core declaration.
Shared cases cover provisional macro hits, scoped misses and target
ownership of primitives and the object root.

## Metadata references during import (2026-12-15)

A .NET semantic reference queried `System.String` before the core assembly
was imported. Both ordinary and preferred-assembly lookups kept the early
miss after setup. Both compiler sources now avoid caching during setup.
Shared tests also cover an early hit displaced by a better namespace match.

## Core assembly access before setup (2026-12-15)

Fresh .NET compilations returned null for the metadata, runtime and
emission cores until another query started setup. The target now asks
the compilation to initialize before reading those values. Shared
target contract tests also verify that neoCLR native metadata rejects
the reflection core query before loading any references.

## First source container query (2026-12-15)

Tests on fresh compilations observed null for `Assembly` and `Module`
and a null reference exception from `ReferencedAssemblySymbols`. The
public getters now use the same initialized module. Shared tests verify
module, assembly and namespace identity across repeated reads.

## Reference lookup before and during setup (2026-12-15)

A .NET regression test queried a core reference first and reproduced a
null loader exception. A second test paused a semantic reference import
and observed a concurrent global namespace query return early. Both
queries now wait for setup. The concurrent test verifies that the final
merged namespace includes both source and imported roots. Shared tests
cover reentrancy, namespace identity, retry and reference routing.

## Macro diagnostic ownership (2026-12-15)

A reduced bootstrap probe turned RAV0103 on an unrelated tree into
RAVM003. The same probe retained only one of two equal messages from
distinct trees. The combined compilation never included that unrelated
tree, so the absence of an error there could not establish a dependency.

Both compilers now restrict cycle detection to the authored inputs and
enumerate the combined compilation's diagnostics at most once per check.
Diagnostic merging uses the lowering pass's ordered file mapping and
compares locations directly when both results use the same tree. Across
different projections of one file, exact coordinates are unavailable.
Matching still relies on descriptor, severity and message arguments there.

## Recovery with mixed macro declarations (2026-12-15)

A broken `macro` left a valid `IMacroDefinition` class unresolved
with RAVM010. A broken class also prevented a valid `macro` from
expanding. Both cases failed in the C# bootstrap compiler, which only
considered `MacroDeclarationSyntax` during recovery.

The classifier now groups errors by tree and consumes ordered spans
during one declaration walk per affected file. A declaration with
multiple errors is masked once. Shared tests check repeated and unordered
errors, source positions, unchanged trees and errors outside declarations.

## Mixed local macro diagnostics (2026-12-15)

A broken `Inspect` declaration and a working `Answer` macro produced
a partial compilation. After editing only the consumer, RAV2100 remained
on the old signature tree. The artifact had retained only lowered trees.
The workspace regression failed in both diagnostics-first and symbol-first
orders. The new mapping records file indices for all three projections,
including trees where invalid declarations have been masked. The shared
tests use identical file paths to rule out accidental path-based matching.

## Accessors on constrained receivers (2026-12-15)

IL verification rejected `left[i].FullSpan` in the macro tree comparison.
A generic node value reached a getter expecting a reference. A reduced
struct interface access also crashed the test host. Indexing a parameter
constrained to `IList<int>` failed earlier in binding with RAV0021.

Property and indexer access now share receiver and dispatch logic. The
regression verifies the assembly before invoking getters and setters
through a stream constraint, a collection interface and a list interface.
It checks both the returned values and the original storage.

## Incremental option compatibility (2026-12-15)

The bootstrap compiler carried an old diagnostic result across a switch
from `Panic` to `Abort`, removal of a neoCLR terminal failure contract
and a change in array covariance. Null narrowing also affects binding and
was missing from the same check. Both implementations now reject those
transfers and preserve reuse for equivalent failure contracts. Tests
exercise the plan decision and the actual presence of carried diagnostics.

## Stale diagnostic results after a nested change (2026-12-15)

An inherited empty diagnostic array could transfer across a nested edit
even when the current owner had since produced diagnostics. The old
loop copied the empty array and then skipped the newer ineligible result.
A shared regression failed against the C# seed. Both implementations now
look up the newest owner result directly before applying the reuse rule.
An eligible empty result still transfers across a nested change.

## Detached nodes and diagnostic reuse (2026-12-15)

A detached method caused `IsChangedExecutableOwner` to pass a null
tree to a concurrent dictionary. Both implementations now guard
tree-specific reads and writes. The shared regression creates a
detached red node from the same green method as an attached node.

A second regression found that the diagnostic transfer test helper
returned true immediately after a local store. It now ignores the
current dictionary, while still recognizing diagnostics transferred
through an exact key or a matched owner.

## Assignment of integer constants (2026-12-15)

Storing zero in a `ConcurrentDictionary<SyntaxTree, byte>` during
incremental state registration failed with RAV1504. Assignment had lost
the constant value by checking only the expression type. The binder now
passes the expression to the shared classifier. Both implementations
return immediately for ordinary implicit conversions and unwrap the
source once on the slower path. A generic service parameter lets the
bootstrap adapter use a readonly struct without boxing on the fast path.

The .NET regression reads back 255 after assigning `250 + 5` through
ten writable destinations. Diagnostic tests reject negative, oversized
and nonconstant integers for byte array elements. All 13 classifier
contracts passed against the isolated Raven implementation, which
also passed IL verification.

## Generic method groups (2026-12-15)

Passing `services.IsChecked` from the expression classifier to the numeric
evaluator produced unverifiable IL. Tests with a reference service passed,
but capturing `IConvertible.GetTypeCode` on an integer threw
`InvalidProgramException`. The .NET emitter now supplies an object receiver
for either instantiation. The regression invokes the resulting delegates
for both integer and string values.

## Promoted properties after an edit (2026-12-15)

The member hover fixture used a plain constructor parameter as a public
property. A reduced compilation reported RAV0103. With `val Name`, the
first query correctly found a property, while a second snapshot returned
the constructor parameter. Both declarations share a location. The old
null-conditional name check also allowed a missing symbol to pass.

Both compilers now skip parameter-location descriptors for properties
and capture fields. The workspace regression requires a property before
and after the edit and still checks that no root binder was created or
expression rebound. Shared tests retain ordinary parameter reuse and
exclude function expression parameters and their declarators.

## Diagnostic owner mismatches (2026-12-15)

A runnable file was stored under a single compilation unit, yet its
diagnostics were grouped by descendant statements and functions. The
resulting empty entry lost errors such as RAV0103 on reuse. A second
regression showed that two distinct macros shared a compilation-unit
key because the syntax lookup omitted macro declarations. Both sources
now use the incremental analyzer's executable owner predicate, with an
explicit root for runnable files. Tests cover both regressions, restoration
after a source offset change and cancellation during reconstruction.

## Type fallback survived binding removal (2026-12-15)

After a type query, removing a binding only removed its direct type entry.
The next query recovered the old type from the location index even after
the symbol changed. A C# semantic model regression reproduced `int` after
rebinding to `string`. Removal now clears both lookups together. Shared
tests cover visibility during diagnostics, the type-only fallback across
equivalent syntax nodes and isolation between syntax trees.

## Bound syntax traversal (2026-12-15)

A union case can carry a default immutable argument array. Enumerating
that array threw during source propagation. Both traversals now skip absent
arrays while visiting populated ones. Reverse lookup also checks tree
identity before matching by kind and span, preventing cross-document
matches. Shared tests cover both cases, a cycle with a source-bearing
sibling, and a chain of 10,000 nested nodes. Explicit frames preserve the
child order used to choose a synthetic parent’s source location.

## Method groups and array overloads (2026-12-15)

The bound syntax property cache exposed RAV0121 for a method group passed
to `ConcurrentDictionary<TKey, TValue>.GetOrAdd` when `TValue` was an array.
Array parameters skipped the named-type branch and accepted the method
group’s error placeholder as a value. Both implementations now use the
natural function type for ordinary conversions, rejecting a missing or
erroneous type. Delegate signature checks still run first.

The shared argument tests cover an absent natural type. A .NET execution
test calls the factory and checks that it returns the key in an array.

## Reentrant operation lookup (2026-12-15)

The semantic access gate serializes ordinary queries but permits nesting.
A nested lookup can publish an operation before the outer lookup finishes.
An unconditional cache assignment then replaced the nested result. Both
query cores now return the first published instance. The regression enters
the same query during creation and checks identity on subsequent reads.
Failed lookups remain retryable, and validation and cancellation still
apply on a cache hit.

## Primary-constructor field retention (2026-12-15)

The pattern operation port exposed extra private fields for every plain
primary parameter, even when forwarding arguments or initializing a
single property. Reading member syntax before field synthesis now avoids
retaining these inputs. The decision is conservative until member bodies
can be bound. Revisit shadowed references and initializer blocks when
semantic capture tracking is available.

The .NET regression constructs a derived instance, reads initialized values
and checks its private fields. Struct equality now follows the stored length
in the test, independent of the string used to compute it. Partial declarations
preserve reads across parts. The shared capture tests exercise the C# and
Raven analysis helpers independently of the binder.

## Operation constant values and generic consumers (2026-12-15)

Literal values and constant patterns can carry null. Both compiler APIs
now annotate these payloads as nullable. The operation comparison also
exposed a distinct emitter issue. The .NET emitter now annotates generic parameters so the
surrounding nullable context cannot introduce an implicit notnull constraint.
A nullable-enabled C# caller passing `OperationVisitor<string?>` or forwarding
an unconstrained T compiled with zero warnings after reproducing CS8714.
All 280 operation interface entries now match, including reflection states
for `Accept<TResult>` and the interface-constrained symbol getter.

## Operation factory dispatch (2026-12-15)

The factory ran a 99-case kind switch before dispatching on the same
bound node again. Only blocks, member references and the array creation
fallback needed the earlier result. They now choose their kind directly.
The shared helper unwraps transparent nodes without recursive factory
calls. Tests cover 1,024 nested wrappers, comprehension syntax, member
classification, unknown operators and all combinations of lifted and
checked flags.

## Generic storage and constructor initialization (2026-12-15)

The RAV9006 warnings in `MapEntry<K, V>` reduced to `self.item = item`
in a generic class. The same constructor worked in a non-generic class.
The original backing field identified its property, but the substituted
field inherited a null association. Both compiler implementations now
project the association on the constructed owner. The analyzer continues
to apply its existing control flow and receiver checks.

## Return diagnostics inside lambdas (2026-12-15)

A generic fallback lambda containing a local function and one invalid
explicit return produced multiple conversion errors. The syntax walk
included local function returns while the bound walk skipped them.
Matching by index could therefore report the outer error on an inner
expression. The bound statement now records the authored expression
directly. A single walk checks explicit returns and ignores nested
callables. This removes the parallel list, syntax array and ancestor
searches. The regression requires exactly one error at the bad literal.

## Iterator lambda inference (2026-12-15)

The binder collected and normalized every yield type during delegate
replay and after rebinding, even though those paths only needed
presence. Both sources now separate detection from inference.
The inference walker allocates a candidate list only on the second
usable yield. A missing sequence definition produces the error symbol,
while an ordinary lambda does not look up a sequence definition.

## Async iterator cancellation selection (2026-12-15)

Both binders previously built several candidate arrays and formatted
the member name even when there was nothing to report. The C# and Raven
helpers now scan once per request, stop at the second marked token and
defer formatting until reporting. Regression cases cover ordering,
lookups, syntax fallback and diagnostic locations for methods and lambdas.

## Await-for adapter and lookup lifetime (2026-12-15)

The C# visitor used to allocate a separate adapter, resolve the source
assembly again and repeat the token metadata lookup for each factory
parameter. Both implementations now use one visitor per rewrite. Tests
cover missing and present token types across independent rewrites, local
ownership, awaiter identity, void results, conversion and disposal.

## Constructing a state machine after rebinding (2026-12-15)

The cache accepted a rebound declaration but construction rejected it
with “State machine constructed for different method.” Both iterator
entry and async member tests reproduced the failure. Signature equality
alone also let unrelated methods without syntax share storage. Both
sources now share the declaration and slot checks between the cache and
the synthesized symbols. The cache uses reference keys for repeat calls
and scans the emitted machines once on a miss. Async member construction
uses the current parameter keys and the original fields by position.

## Capturing iterator lambdas (2026-12-15)

An outer parameter read in MoveNext failed with a missing parameter
builder. A local captured by the same form of lambda yielded 0 and 1
instead of 42 and 43. The visitor had created fresh iterator storage for
the outer local and the iterator had no path back to the shared frame.

Both compiler sources retain the closure separately from the instance
receiver and skip captured locals during hoisting. The .NET emitter
loads the frame for the synthesized methods. Shared tests cover storage
and construction. Runtime tests enumerate the returned sequences after
the enclosing call has returned and exercise a later local assignment.

## Boolean result of the synchronous iterator fallback (2026-12-15)

The unused synchronous MoveNext of an awaited iterator previously contained
a numeric zero tagged with the Boolean type. Both implementations now use
a false literal with a Boolean value. Shared tests cover that value, the
async wrapper path without awaits and the synchronous path. Repeating
body preparation must preserve the original source and synthesized bodies.

## Iterator storage and constructor order (2026-12-15)

Preserve address flags and fixed-local information when the iterator
visitor rebuilds bound nodes. Allocate the retained-declarator list only
for locals that remain on the stack. Skip the catch builder for try/finally.

The isolated Raven visitor initially failed all three new tests because
its field initializer read the inherited `Dispatch` before base construction.
Both implementations now build the body helper in the constructor body.
Keep class initialization order unchanged. Review whether Raven should
diagnose inherited instance reads in field initializers, which C# rejects.
The current compiler accepts this unsafe read.

## Iterator catch guards after suspension (2026-12-15)

The visitor copied catch guards verbatim while rewriting the body. A
guard reading a source parameter failed emission because MoveNext has
no corresponding parameter. Delegate to the generated catch-clause
visitor. Both true and false .NET filter cases failed before the fix.
All 56 focused iterator and exception tests passed afterward.

## Enumerator cleanup across suspension (2026-12-15)

A .NET IEnumerator can own resources even though the interface does not
declare Dispose. Both early consumer disposal and breaking out after a
yield reproduced a leak. State-machine loops now follow the ordinary
for-loop runtime check on open .NET reference types. Statically resolved
value-type calls use the enumerator address. Tests exercise a List<int>
cursor, an IEnumerator backed by a disposable iterator and a configured
disposal protocol that must never probe for System.IDisposable.

The shared loop builder also replaces the iterator’s deferred statement
sequence and extra list for acquisition. Pattern binding admits only a
parameterless instance GetEnumerator or a single-receiver extension.

## Async return racing enumerator disposal (2026-12-15)

The baseline intermittently observed zero disposals after awaiting a
return from a for-loop. Observing the task inside Dispose reproduced the
premature completion deterministically. Async cleanup analysis now detects
finally blocks as well as use declarations. Both select the existing
protected completion exit. The test records the task state inside Dispose
so scheduling of the awaiting test cannot hide a regression.

## Signed iterator ranges at integer limits (2026-12-15)

Eight .NET cases reproduced wraparound on the next MoveNext after yield
and continue. The old iterator visitor added the step without checking
the signed domain. Both compiler sources now share the async range
algorithm with iterators. Test the positive branch against MaxValue minus
the step and the negative branch against MinValue minus the step. Only
the applicable subtraction is evaluated. This covers the minimum step
without negating it. All eight cases now terminate with the expected values.
The tests cap enumeration to catch future wraparound without hanging.

## Loop control in state machines (2026-12-15)

The iterator visitor duplicated the label stack and transfer resolution
already implemented by `LoopLowering`. Reuse it through a shared visitor
base, including its scope for a for-loop left intact. The .NET regression
resumes inside a try, continues the outer loop, then breaks out of it.
It verifies the yielded sequence and cleanup timing for range and
enumerator loops. Check signed range advancement separately during the
range port. The iterator path lacks the overflow guard in async lowering.

## Iterator storage registration (2026-12-15)

The visitor previously tracked local symbols and generated names separately
from the machine. A fresh visitor could start again at `_local0` and replace
a previously registered mapping. The walker now uses the machine’s map and
field count. This removes two sets and the second dictionary. Field insertion
no longer copies all earlier fields. Requesting an immutable snapshot now
costs a copy, so retain that snapshot when reading multiple entries.

The nullable loop variable uses a typed `if let` capture in Raven. The
untyped binding retains its nullable type. No language rule changed.

## Iterator body scope and result lifetime (2026-12-15)

The MoveNext visitor used to default every rewritten block to a fresh
IL scope. Keep the source scope flag and disposable locals together,
including when prepending the initial state reset. Construct the result
local and protected exit once alongside the initial state. This removes
the visitor's top-level flag, nullable result setup and repeated conversions
of compiler-created Boolean literals.

## Iterator resume labels and scope lifetime (2026-12-15)

The visitor previously rebuilt every try as user-authored and dispatch
reconstruction reset the block scope flag. Preserve the region kind,
scope flag and disposable locals. Record each state's current target in
one indexed list and reuse equality and ordering operators within that
machine. The shared tests cover nested routing and operator lookup reuse.
The .NET runtime regression disposes at each yield before, within and
after a nested try/finally.

## Explicit returns in a final match arm (2026-12-15)

A statement-context conditional appended a synthetic unit value after
a return. Endpoint analysis already handled these branches, but a
trailing match still tried to convert the unreachable unit to the
method result and reported RAV1503. The binder now checks the existing
abrupt-expression facts before discarding a value. A completing branch
still discards its result. Both ordinary and pattern conditionals are
covered. Carry this rule into the future Raven binder port.

## Interface-valued conditional branches (2026-12-15)

IL verification rejected the Raven iterator constructor even though its
four contracts ran correctly. The source and substituted constructors
both implement MethodSymbol, but the CLI stack merged them to object.
The reduced source test reproduced the failure. Store each reachable
branch in an interface-typed local before the join, as described in
[interface result emission](interface-coalescing-emission.md).
The emitter is still C# code. No source rule or target selection changed.

## State machine capture collisions (2026-12-15)

The bootstrap compiler yielded `[0, 0, 42]` instead of `[17, 23, 42]`
for generic parameters named state, current and local0. An async method
adding state and builder after suspension returned 24 instead of 42.
The original Raven symbols also generated duplicate `_state` fields.
Both implementations separate argument storage from generated control
fields and build the ordered fields from one snapshot of the parameters.
Keep the source parameter names intact for diagnostics and named calls.

## Pending iterator cleanup (2026-12-15)

Each suspension previously copied the entire active finally stack into
an immutable array, then disposal sorted the state dictionary. A yield
now retains one frame linked to its enclosing scopes. The frame holds
the rewritten finally block once the visitor reaches it. The list is
allocated only for protected yields. Its conditions compare distinct
resume states, so lookup does not depend on numeric order.

The tests cover two suspensions with different active scopes and a
delegated asynchronous cleanup that throws. Keep catch-free finally
composition separate from target-specific cancellation and fault handling.

## Async iterator cancellation lookup (2026-12-14)

The cancellation setup previously wrapped one conditional in a list.
Both versions pass it directly into the immutable restart block. They
resolve typed equality once for the same token type and skip the
getter lookup if the link factory is missing. The shared fixture
rejects repeated equality lookup. The existing fallback to the method
token on incomplete runtimes is documented in the runtime contracts.

## Iterator helper allocations (2026-12-13)

The original .NET iterator helpers copied short arrays and temporary
lists into immutable blocks. Both implementations now construct the
fixed-size blocks with immutable arrays. The runtime adapter supplies
cancellation setup only for async enumerators that need it. Its current
implementation creates a list containing a single conditional. When
porting the cancellation logic, pass that statement directly and reuse
the token equality lookup for identical receiver and argument types.

## Iterator return type identity (2026-12-13)

A nested type named `IAsyncEnumerable<T>` or `IAsyncEnumerator<T>`
could pass a namespace-only test. Require a top-level definition in
`System.Collections.Generic` for standard async iterators. Both ports
share the same tests for lookalikes, malformed signatures and nested
function yields. The configured runtime contract still governs native
generator availability.

## Unchanged delegation blocks (2026-12-13)

Both implementations rebuilt a statement block even if visiting its
children made no changes. The generic list visitor yields a fresh
sequence. The delegation pass now uses the immutable statements already
held by the block and allocates a builder only on the first replacement.
Rebuilt blocks keep the original disposal locals and IL scope flag.
The shared test originally failed on both implementations. The generic
visitor contract remains unchanged.

## Optional async enumerator factory arguments (2026-12-13)

The binder accepted factories with optional parameters, but expansion
supplied zero-initialized values even when the parameters declared other
defaults. A factory with defaults 41 and true returned the wrong cursor.
Bind omitted arguments through CreateOptionalArgument and carry the
immutable argument vector on ForIterationInfo in both codebases. Reuse
it directly for instance calls without forwarded cancellation. A forwarded
token must leave all unrelated defaults unchanged. This corrects the
implicit call without changing the persistence of parameter metadata.

## Async enumeration receivers (2026-12-13)

AwaitLoopLowering builds the acquisition arguments in a single pass.
The extension receiver already occupies parameter zero. Prepending it
to a full vector of defaults supplied one argument too many. Forward
cancellation only to matching parameters. Reuse an addressable cursor
for advance, current and disposal when the enumerator is a value type.
Keep labels around the loop and preserve incomplete bound nodes during
recovery. The shared tests cover already-bound extension calls independently
of source lookup.

## Binary operands across await (2026-12-13)

A method returning Read() + await gate produced invalid IL even with a
completed task. IL verification found inconsistent evaluation stack depths
on the resume path. Before capture analysis, materialize eager operands in
source order if the right subtree awaits. Count awaits during the existing
walk and keep nested functions independent. Short-circuit operators retain
their conditional evaluation. The regression changes observable state
while suspended and verifies that the left call runs exactly once.

The bootstrap async entry point still needs a Raven translation. Native
neoCLR lowers waits through runtime helpers instead of resuming MoveNext.
Verify cancellation inside an operand when validating that path.

## Async loop cleanup policy (2026-12-13)

The async method and lambda entry point expanded synchronous loops with
unwinding before consulting the runtime disposal contract. The second pass
could no longer find the loop. Require an explicit policy at every call and
run conditional-call removal and loop lowering once. Native neoCLR already
requests explicit cleanup. The .NET regression suspends inside the loop,
returns the first item after resumption, checks one disposal and inspects
exception regions when both unwinding and async exception capture are off.

## Async loop destinations and recovery (2026-12-13)

The old async visitor walked each rewritten body again to redirect
transfers. Both implementations now use the scoped loop destinations
while visiting the body, including break and continue expressions.
A retained loop shields its own unlabelled transfers. Incomplete bound
iteration records, such as a non-generic iteration without an acquisition
method, remain available for recovery instead of dereferencing a missing
symbol. A valid instance acquisition has zero parameters and an extension
acquisition has one. No optional arguments are synthesized.

The shared tests cover nested labels, range overflow, array temporaries,
both acquisition styles and both cleanup policies. Revisit lazy allocation
of the label map for methods with no named loops when profiling the
complete bootstrap.

## Hoisted resource cleanup and async exits (2026-12-13)

C# and Raven now share the same exception and cancellation cleanup
algorithm. The target still selects exception capture, cancellation
and disposal protocols. The C# scope adapter walks active locals
backwards, skips retained locals and appends cleanup directly. This
removes intermediate lists and iterator chains for scope exits.

The shared tests cover reverse disposal, field clearing, reference
guards, exception identity and builder receiver kinds. The follow-up below
confirmed that user-defined inequality could run during disposal.

## Disposal guards bypass user-defined operators (2026-12-13)

A disposable class whose inequality operator increments a counter and
returns false exposed the same defect before and after suspension.
Both versions now construct a null pattern without resolving operators.
The same check protects lifted enumerators and combined cancellation
tokens. Ordinary source comparisons retain overload resolution.

## Async completion keeps task-valued results (2026-12-13)

A suspended `Task<Task>` method returning `Task.CompletedTask` produced
a null inner task. The return rewriter classified the property as empty
before consulting the builder. Both implementations now restrict that
shortcut to resultless completion. The runtime regression suspends on a
gate and checks the returned task after resumption.

The two completion paths also disagreed on receiver addresses and used
incomplete lists of primitive defaults. Shared lowering now selects each
receiver's representation independently and constructs typed defaults
for synthesized values, including custom structs and type parameters.
Coverage lives in `AsyncCompletionLoweringContractTests` and
`AsyncReturnExpressionTests`.

## Expression tree parameter recovery (2026-12-13)

A malformed bound lambda can present the same parameter symbol twice.
The initial port used Dictionary.Add and threw ArgumentException on the
second declaration. Both sources now decline the conversion before
building a Lambda call. Distinct references to one valid parameter reuse
its immutable local access. RepeatedParameterDeclarationDeclinesTheConversionWithoutThrowing
covers the recovery path in both implementations.

## Checked binary arithmetic in expression trees (2026-12-13)

The binder already records checked integer arithmetic in the operator
flags. Expression tree lowering matched only the unflagged values and
could return no tree. Both implementations now select AddChecked,
SubtractChecked and MultiplyChecked for the corresponding checked
operators. They leave the existing handling of unsupported flags intact.
The new shared factory tests failed on all three operations before the
fix. The .NET regression cases inspect the public expression node kind
and exercise the compiled delegate in nested overflow contexts.

## Unsupported lock operations (2026-12-13)

Lowering used to throw when a profile omitted System.Threading.Monitor
or supplied no unique matching overload. Both CLI targets now resolve
the pair through the runtime contract. The binder reports RAVT008 on
the lock keyword for a valid gate when the pair is unavailable. Invalid
value gates keep their existing diagnostic. The regression fixtures
cover unavailable, ambiguous and malformed operations and the .NET
runtime tests cover single evaluation, return and exceptional exit.

## Tuple signatures in partial types (2026-12-13)

Declaring a tuple-valued base property before binding a partial derived
class could leave the base signature with an error type. Valid overrides
then produced RAV0307. Preliminary declaration now resolves each element
in the enclosing generic context and passes names and types to the same
tuple factory as full binding. Unresolved elements retain the fallback
so full binding can report the original error.

PartialPropertyOverrideQueryOrderTests forces early declaration and
checks the tuple names, target representation and override in both tree
orders. The neoCLR cases use a reference assembly probe on .NET.

## Lowering incomplete copy expressions (2026-12-12)

Binding can retain a `BoundWithExpression` without a selected method when
the call is ambiguous or unsupported. The old lowerer threw while looking
for that method. Both implementations now preserve the binding reason in
an error expression and skip the invalid call. The shared regression is
`WithExpressionLoweringContractTests.FailedMethodSelectionPreservesTheBindingError`.

## Copy conventions for single-member updates (2026-12-12)

The shared binder used to probe `WithX` first for a single assignment. It
reported RAV0103 on valid `Update`, `With`, `Clone` and copy constructor cases.
When both `Update` and `WithX` existed, the single-entry fast path called
the wrong user method. Binding now uses the documented strategy order at
all arities. Missing or incompatible member methods are reported only after
the copy alternatives fail. A clone must have writable instance members.

The shared binder is still in C#. Keep this selection order when porting
it. Lowering in either language must use the strategy already chosen.

## Nested construction with initializers (2026-12-12)

On .NET, returning `Outer(Inner() { Value = 4 }) { Extra = 2 }` lost the
assignment to `Extra`. A direct local declaration kept it. Lowering the inner
initializer produced a block, and storing that block in a temporary caused
the outer construction to return before expanding its own initializer.

Both sources now store block inputs before constructing the instance, apply
the entries to that instance in source order and return it for expression
use. The rewritten argument sequence is materialized once. The existing
object creation rules apply unchanged. See `ObjectCreationLoweringContractTests`
and `MemberInitializerConversionTests.DotNet_NestedConstructorInitializersPreserveBothAssignments`.

## Portable enumerator receiver validation (2026-12-12)

The previous reference enumerator check accepted static parameterless
`MoveNext` and `Current` getter symbols. Invocation lowering then tried to
convert the receiver to the type of the nonexistent first parameter.
Both compiler sources now decline these inconsistent iteration plans.
Static extension acquisition remains valid when it takes one receiver.
`PortableLoopLoweringContractTests` exercises both invalid members and
the two supported acquisition styles with early and late cleanup policy.

## Transfer destinations after interrupted loop visits (2026-12-12)

The previous `while` and `loop` lowering paths popped the active destinations
only on normal completion. A failed body visit could leave a stale destination
in a reused visitor. Both implementations now save the enclosing pair locally
and restore it in `finally`, including for retained `for` loops. Named targets
are removed when their labeled loop exits. `LoopLoweringContractTests` checks
the restored targets after exceptions and verifies that a retained inner
loop can still refer to either label on an outer loop. Source rules for
`break`, `continue` and labels are unchanged.

## Scope-exit cleanup and nullable bound types (2026-12-12)

`BoundExpression.Type` can be absent, for example on a namespace operand
in a recovery tree. The original C# cleanup traversal dereferenced it when
saving a return or value-block result. The Raven translation exposed that
assumption. Both versions now evaluate untyped operands without requesting
a temporary, and preserve the original block's IL scope flag. This changes
no source-language rule for valid return values.

`ScopeExitCleanupContractTests` covers both recovery paths, value capture,
partially initialized scopes, conditional and unconditional forward jumps,
and loop transfers in expression and statement form.

## Grouped resource lifetimes (2026-12-12)

The previous synchronous and async rewriters acquired every binding of a
single `use` declaration before entering one protected region. A failed
initializer could leak earlier resources. A throwing cleanup could skip the
rest of that region's cleanup list.

Both compiler sources now wrap the remaining work after each acquisition.
The innermost cleanup runs first and earlier lifetimes unwind independently.
The target contract for terminal faults without unwinding is unchanged.
`UseDisposalContractTests` checks resource ownership and pin cleanup against
both sources. The .NET `UseDeclarationCodeGenTests` exercises both failures
and checks the escaping exception and actual disposal order.

## Propagation at statement boundaries (2026-12-12)

The previous block visitor tried rewriting an initializer, then revisited
the statement when the initializer was unchanged. Rebuilding a declarator
from just its local and initializer also lost the fixed address and pinned
local. The new pass appends directly to the owning block. It uses the
ordinary declarator visitor or updates the success initializer with both
fixed fields intact. A propagated declaration stays separate from later
initializers so its cleanup scope starts at the same point.

A standalone contract output of logical `Void` requires no storage load.
The statement pass strips grouping parentheses before testing this rule
or an explicit discarded propagation. A conversion around the output
still runs on success.

## Checked conversions around propagation (2026-12-12)

In a `checked` block, `let value = (byte)Read(fail)?` dropped the
overflow check when lowering split the initializer into statements and
a success value. The .NET regression reproduced that a successful 256
returned without throwing. A parenthesized `checked(...)` expression
already passed because binding wraps it in a parenthesized node.

Both compiler sources use the generated conversion update with the
original destination, conversion, nullable suppression and overflow
flags. Only the success operand changes. Shared tests cover all flag
combinations. The .NET runtime matrix checks overflow, unchecked wrapping
and early return for both syntax forms. The portable numeric conversion
path also consumes `IsChecked`. This does not establish native execution.

## Propagation accessor selection (2026-12-12)

The lowerer could use the first single-out overload when none matched.
Fallback emission used a separate comparison that could equate different
closed types by their original definition. Both paths now use the same
single pass over instance Boolean accessors. The direct success path uses
the payload without attempting to read a case property from it.

The Raven translation uses an explicit typed binding for an optional case
symbol. A null test on the left of `||` does not narrow the right operand
under Raven's [nullability rules](../../lang/nullability.md). This is
intentional and requires no change to the binder.

## Union constructor signatures (2026-12-12)

Erasing both arguments to their original definitions let a constructor
for `List<int>` satisfy lookup for `List<string>`. The new regression
failed before the fix. Both implementations now rank complete signatures
ahead of open projections and reject incompatible closed signatures.
Tests cover shared symbol lookup and a .NET image round trip.

## Consistent construction of unit cases (2026-12-12)

A selected single-unit constructor with no explicit arguments bypassed
unit insertion in lowering. CLI fallback emission could synthesize a unit
for any single-parameter constructor. The shared constructor path checks
the actual parameter type and handles selected and inferred constructors
uniformly. Empty-case lookup skips static constructors and prefers an
instance constructor with no parameters. Shared tests cover both paths,
explicit case targets, payload replacement and generic case projection.

## Stable match input across failed guards (2026-12-12)

The previous lowerer reused any local as the input for every arm. A guard
could change it through an out argument, select a different arm and leave
an exhaustive match with no applicable arm. Reuse now requires an immutable
local. The same rule applies to statement and expression matches. This is
shared lowering behavior, with runtime coverage on modern .NET.

## Imported covariant overrides (2026-12-12)

The Raven pattern rewriter exposed a cross-assembly failure. Calling
`BoundTreeRewriter.VisitExpression` with a non-null expression selected the
generic visitor's broader return type. Reflection reports the covariant
method as a new virtual slot even though it preserves the inherited slot.

Both PE implementations recognize `PreserveBaseOverridesAttribute` and
cache the classification. Explicit and unqualified lookup use the same
override filter. Signature matching ignores reference annotations while
retaining nullable value types, generic substitutions and ref kinds.
The regression emits a library and recompiles a client against the image,
including an unrelated inherited overload. The native neoCLR path still
requires its own override metadata and dispatch validation.

## Closed generic union alternatives (2026-12-12)

In a union of `List<int>` and `List<string>`, a value constructed from `List<string>`
failed its own type test. The binder and lowering could treat the first
alternative as a match because both lists have the same generic definition.
The pattern target and accessor searches now distinguish closed arguments.
The binder retains open signature projection and ignores missing definitions
as evidence of a match. Both implementations prefer an exact accessor on
the same owner and require an instance method returning `bool` with a single
`out` or `ref` parameter. The .NET runtime regression checks both the positive
and negative result. Provider interface extraction stays in emission.

## Missing union case definitions (2026-12-12)

Unqualified case lookup used the nullable original definition as a set key.
This collapsed distinct cases without definitions into one candidate and could
hide ambiguity. Both implementations now use the case instance when its
definition is absent. Shared tests cover that fallback, repeated projections,
lexical order, wildcard scopes, renamed cases and generic arity.

## Invalid nested types in unions (2026-12-12)

Union registration rejects nested types without creating symbols. The diagnostic
walk must stop before requesting binders for those children. A nested class and
a struct containing an unresolved name both produce just the member-kind
diagnostic. This preserves the existing union rule.

## Generic methods on distinct constructed owners (2026-12-12)

The extension candidate builder calls AddImports with the same query tuple
for method and property builders. In CLI emission a substituted source method
could reuse a builder already projected onto a different owner. Projection
then failed and the fallback tried to reflect over an unfinished type.
The reduced failure calls Pick<string> on both Picker<string> and Picker<int>.
Resolve the original source method builder and project it onto the requested
owner before applying method arguments. The C# and Raven symbols already
expose the same OriginalDefinition. The CLI resolver is still C# only.

## Non-generic enumeration inside generic classes (2026-12-12)

The scoped extension cache exposed a difference between the two enumerable
interfaces. A Raven iterator on a generic class worked through IEnumerable<T>
but threw InvalidOperationException through IEnumerable. ILVerify reported an
open receiver at the forwarding call. Both synchronous entry points now use
the same reset and return logic. The regression explicitly invokes the
non-generic interface after typed enumeration to exercise both paths.
IteratorLowerer is still C# only. Preserve this behavior in its future port.

## Lazy extension receiver classification (2026-12-12)

Ten cases failed in both implementations before the correction. Eight attempted
to load a complete parameter list despite a provider query, and two repeated a
receiver lookup. Explicit extension and operator receiver queries now use the
first parameter fact. Ordinary methods resolve their declared receiver once per
classification. Accessor classification preserves the distinction between an
absent receiver and unavailable signature information. Two additional Raven
tests reproduced static property discovery bypassing this distinction.
Discovery now checks the property kind before accepting static candidates.

## Extension receiver applicability and missing signatures (2026-12-12)

The previous property path read the entire parameter list even when the
accessor supplied receiver facts directly. Sharing the method query exposed a
second problem. A default immutable array threw when the query read its length.
The isolated Raven regression reproduced this failure. Both implementations
now reject an unavailable signature, accept an initialized empty signature for
count queries and use one snapshot for required counts. A provider that rejects
a query remains authoritative. Tests also exercise constraint order, ref-like
arguments, cyclic type arguments and delegation of substituted bounds.

## Extension receiver substitutions (2026-12-12)

Both the original binder and conversion lookup accepted a rank-two array
against a rank-one receiver. Both retained the first substitution after the
second argument of a pair failed to match. The shared matcher now checks rank
before binding elements and restores the incoming substitutions on failure.
It only copies a nonempty map when matching multiple arguments. A malformed
collection without an element argument no longer causes an indexing failure.
The regression tests cover both conversion policies, rollback after widening,
interface and base fallback, array shapes, literal types and nullable arguments.

## Nested extension scope discovery (2026-12-12)

Filtering the outer member list by the requested name could hide a nested
container. Static searches could also stop at a parent without extension
members. Both implementations now visit nested types independently of the
outer type's eligibility and apply exact or ordinal prefix matching before
classifying members. The shared tests cover all four member kinds, direct
before nested ordering, namespace boundaries and indexed metadata discovery.

## Iterator pattern storage (.NET, 2026-12-12)

A conditional initializer in extension scope traversal caused the CLI emitter
to request a lambda closure inside an iterator with no lambda. The pattern
assignment path found the correct field but discarded its state machine flag.
All capture loads and stores now use one owner selection routine. The reduced
regressions cover a tuple declaration and a conditional initializer across
two yields, along with successful and failed typed guards. This corrects the
.NET backend. Portable code generation has no equivalent closure owner helper.

## Extension cache publication and scope (2026-12-12)

A cache-only query could force a pending lazy computation, including a
recursive read from its own factory. The C# and Raven caches now report a
miss until the result is published. A published empty array is a hit. Cold
probes skip receiver identity computation and dictionary creation.

A separate regression warmed an empty parent cache before querying a child
that introduced a Read extension. Both namespace and import binders reported
a hit for the unsearched child. Those binders now consult only their own
completed entries. Their live searches still include inherited results.
Preserve that rule when translating the binder hosts.

## Extension lookup results (2026-12-12)

A default result exposed uninitialized immutable arrays. The readonly record
struct now normalizes empty storage and returns safe empty arrays in both
implementations. A failed cache query cannot contribute its output to the
result, even if a provider writes a nonempty array before returning false.
Shared tests cover partial hits, default and empty equality, storage reuse,
first-match order and enumerator disposal.

## Generic arguments passed to interfaces (.NET, 2026-12-12)

The extension lookup translation passed a class-constrained type parameter
to a Symbol extension. The runtime returned the expected values, but ILVerify
rejected two method bodies. A smaller regression passes a local and an indexed
extension receiver to IDisposable and checks both object identity and assembly
verification. The .NET emitter now converts the generic stack value to its CLI
reference representation even when the constraint rules out value types.
Portable interface lowering already handles type parameters explicitly.

## Extension lookup across source and metadata (2026-12-12)

A named search previously filtered nested types by the member name, hiding
extensions in differently named containers. A metadata-only search could also
cache an empty result under the same key as a later source or merged scope.
Lookup now visits nested types independently, caches by source namespace,
honors declaration suppression in merged scopes and queries the metadata
index directly. Instance property discovery accepts both explicitly marked
properties and the classification derived from the source declaration or
accessors.

Six shared cases failed against the previous C# compiler, including an
indexed provider that cannot enumerate its members. The updated C# and Raven
implementations passed all 22 compilation lookup cases.

## Source precedence after provisional metadata hits (2026-12-12)

Simple type and namespace lookup previously cached successful metadata hits
even while source declarations were incomplete. A later source type could
remain hidden, or a merged namespace could lack the source part. Both
implementations now sample readiness before traversing symbols and only
cache complete results. A global indexed namespace lookup also avoids
requesting the same scope twice. `CompilationLookupContractTests` covers
the transition, stable negative results, arity and provider selection.

## Cancellation during namespace expansion (2026-12-12)

A macro can produce many namespace members from one invocation. The previous
enumerator only checked cancellation when advancing to another authored child.
The C# and Raven iterators now check the supplied token before resolving the
model and before each generated member. The shared tests cover cancellation
on an empty document and after the first generated member. A host test runs
the same interruption through an actual macro.

## Stale source declaration references (2026-12-12)

The previous fallback selected the first document with a matching path before
checking its contents. A shorter document could hide the real declaration, and
two matching declarations could bind attributes from the wrong document.
Both implementations now check span and syntax kind before requesting a
replacement model and reject ambiguous matches. Registered trees still win.
`SourceDeclarationLookupTests` checks document order, model requests and null
outputs on failed resolution.

## Generated syntax tree ownership in position queries (2026-12-12)

A registered generated tree and an unrelated source tree can have the same
text. The position overload of `GetSemanticModel` previously tried local macro
projection first and could select the unrelated model. The regression reproduced
this difference from the ordinary overload. Both overloads now check ownership
before projection. `SemanticModelCachingTests` covers the start and end of the
tree and the invalid-position guard. `SemanticModelStoreTests` covers registration,
replacement, transient models, concurrency, retries and local macro projections.

## Constructor identity during signature declaration (2026-12-12)

The compilation-wide constructor pass missed struct primary constructors and
could publish an ordinary source constructor before binding selected the
zero-initializing value constructor. Both implementations now use the same
value-constructor symbol as the binder for parameterized structs and record
structs. The pass also recognizes instance `init {}` declarations, combines
partial declarations, and inspects declared constructors without triggering
completion. The public construction rules are unchanged.

`DefaultConstructorSynthesisTests` exercise the two implementations with
shared symbols. `ImplicitStructConstructorTests` check that signature binding
and completion expose the same constructor, plus .NET execution, neoCLR
semantic binding and portable lowering.

## Explicit owner for neoCLR source async types (2026-12-12)

The previous source classifier compared two nullable assembly names. A detached
symbol and an unset async provider could match. Both compilers now require a
selected provider before comparing the assembly, metadata name and namespace.
Source-core classification still takes precedence. The shared
`SourceTypeProjectionTests` cover absent, different, selected and nested owners,
the .NET default and neoCLR array-shape selection.

## Union value display and nullable runtime signatures (2026-12-12)

When checking a formatter signature, compare `Object.ToString()` and `String.Replace` return types after removing nullable annotations. An intermediate strict comparison rejected .NET’s annotated `string?` return and broke union emission. The shared fixture now supplies the annotated return. It also checks that a static lookalike cannot serve as instance `Replace`, that backslashes are escaped before delimiters and that a missing replacement API still allows quoted output. A missing payload type is checked explicitly before synthesizing the display expression.

## Verifiable exception filter entry (2026-12-12)

ILVerify rejected `PEAssemblySymbol.ReadFriendAssemblyNames` in the Raven port. The CLI supplies an object at filter entry. Storing that directly in a `System.Exception` local happened to execute on .NET 11 but failed verification. The CLI emitter now tests the exception base type before storing and using the value. Nonmatching inputs skip the guard. The regression checks pattern binding, guard failure, untyped fallback and verification. Native neoCLR exception dispatch remains separate.

## Nested captures inside static factories (2026-12-12)

The Raven PE metadata cache exposed a false RAV2204 on `static func(key) => func() => key`. Capture analysis had already excluded declarations owned by the factory, but merging the nested capture list added them back. Apply the same ownership check during the merge. Preserve captures from outside the factory so a static boundary still diagnoses them. Regression coverage checks the semantic model for both kinds of factory, the diagnostic for an enclosing local and separate closure storage on .NET.

## Union value access parity (2026-12-12)

SynthesizedBodyUnionStorageTests exercises declared and positional tags, null fallback, successful and missing by-reference outputs, and the shared nullable payload guard. The generated success branch stores a converted payload only after the required checks.

## Union storage identity (2026-12-12)

A case in a different carrier can have a different slot from its own declaration ordinal. SynthesizedBodyUnionStorageTests covers that distinction, initialization of inactive fields, case backing-field reads and writes, and checked one-based byte tags. The initialized carrier and the output lookup now select the same payload.

## Overloads suppressing generated record methods (2026-12-12)

A generic PrintMembers<T>(StringBuilder) or PrintMembers(ref StringBuilder) prevented synthesis of PrintMembers(StringBuilder), causing an emission exception. RecordDisplayParityTests now compares both records with Roslyn. SynthesizedBodyRecordDisplayTests covers the declaration check and base method selection against both implementations.

## Record display member selection (2026-12-12)

Use the by-value Append(object) overload even when a by-reference overload exists. SynthesizedBodyRecordDisplayTests covers the conditional space in ToString, member order and visibility, one Append lookup per nonempty body and the stack check for an empty record.

## Record Equals method selection (2026-12-12)

Virtual dispatch now resolves Equals(object) with a by-value parameter instead of assuming exactly one single-argument instance method. SynthesizedBodyRecordOperatorsTests covers the by-reference lookalike, derived null guards, object and typed equality, field order and the number of comparer definition lookups.

## Synthesized value and by-reference overloads (2026-12-12)

While testing record overload resolution, the source symbol table dropped the second synthesized overload before lookup. Compare RefKindFacts.IsByRef for each corresponding parameter alongside type equality. SourceNamedTypePortContractTests covers ref, out, in and readonly-reference parameters, duplicate suppression and insertion order. Source declarations with syntax keep their existing identity rules.

## Record operator overloads (2026-12-12)

Generated inequality previously required exactly one static two-argument op_Equality. Match both operand types and passing modes before negating the result. SynthesizedBodyRecordOperatorsTests covers the unrelated overload, identity and null guards, and value-type receiver addressing.

## Record hash resolution and local identity (2026-12-12)

Resolve the instance Add<T>(T) and parameterless integer ToHashCode members by signature. Ignore static lookalikes. Compiler-created hash and formatting locals are implicitly declared in the symbol model. SynthesizedBodyRecordHashTests checks the accumulator identity, prefixes and field inputs in both implementations.

## Record storage and inherited properties (2026-12-12)

Copying, hashing and equality enumerate declared instance fields in order.
An unconstructed source record already owns the right field symbols.
Constructed records still project each field and disambiguate substituted
fields by original symbol identity. Static and constant fields are excluded.

The fallback for inherited deconstruction properties now walks the base chain
iteratively with a reference identity guard. This terminates on erroneous
base cycles and retains base-first order. Explicit deconstruction lists take
precedence. Base equality selection ignores generic and by-reference overloads.

## Deconstruction follows the generated outputs (2026-12-12)

Union binding excludes by-reference constructor inputs when creating the
output parameters of Deconstruct. Synthesis used the output count to truncate
the unfiltered constructor list before skipping by-reference inputs. That
could omit an assignment for a later payload. Both implementations now look
up each output by its bound property name.

Record synthesis matches each property to its original output index even
when a getter is unavailable. Both paths build the assignment list directly
and finish with an implicit unit return. They use the declared unit return
type and classify conversions without user-defined operators.

## Runtime member selection in synthesized bodies (2026-12-12)

Generated record equality and union formatting issue ordinary instance calls.
The old helper compared only parameter types, so a static, generic or by-ref
overload could win by declaration order. Both implementations now require a
non-generic instance method with by-value parameters. Reference annotations
continue to use the target ABI projection.

Getter lookup skips indexers and checks the requested receiver kind through
the base chain. EqualityComparer<T>.Default requires a static getter. Union
formatting uses instance getters. Field-only properties still read storage
directly and value receivers still request an address.

## Synthesized method body views (2026-12-12)

A single-body request for `BoundTreeView.Both` previously returned a lowered
body on a cold lookup and an original body once the original was cached.
Like SemanticModel.GetBoundNode, single-body lookup now rejects Both.
It also rejects unknown view values. BoundTreePrinter still handles Both by
requesting Original and Lowered separately.

Creation can reenter lookup before the original is registered. Both compilers
keep the first published original and lower that instance. A missing body
remains retryable. The .NET emitter and the shared portable emitter continue
to request Lowered.

## State-machine identity across rebinding (2026-12-12)

Rebinding an async method or iterator under a different method key could
register the same type twice for emission. Replacing an iterator lookup with
a different captured receiver type could also drop the earlier type. Both
compilers now enumerate creations in order, independently of method aliases.
Lookup still prefers symbol equality, then matches syntax tree and span.
Iterator reuse also checks the captured receiver when one is requested.

The .NET emitter reads both lists. The neoCLR emitter reads the shared async
list. Neither the persisted metadata layout nor target policy changes here.

## Type factory first use and delegate fallback (2026-12-12)

Calling `CreateTupleTypeSymbol([])` on a fresh .NET compilation reached unit
construction before the source namespace existed and threw NullReferenceException.
The host now ensures setup before creating the unit symbol and checks again for
one created during setup. The shared factory requests the same symbol for an
empty tuple in both implementations.

The nominal delegate fallback previously appended a generic arity to every
metadata name. Parameterless Action is non-generic. Both implementations now
look up `System.Action` directly and return its definition. The shared regression
exercises the fallback with no System namespace available.

## Repeated source namespace segments (2026-12-12)

The same extra registration found in unit setup also occurred for ordinary
source namespaces. A two-file compilation declaring `Outer.Inner` with both
block and file-scoped syntax returned multiple entries for `Outer`. Each
segment now relies on the constructor for registration. The leaf retains both
syntax references in file order. Creating a segment invalidates the namespace
lookup cache, including misses recorded after declaration completion.

## Duplicate source members for unit (2026-12-12)

A .NET compilation of an empty file exposed multiple entries for the same
`System` namespace. Compilation repeated the registration already performed by
the constructors of both the namespace and the default unit type. Removing
the two extra insertions preserves ordinary namespace lookup and makes member
enumeration agree with it. The regression checks both levels by identity.

## Generic inference from a nested type's owner (2026-12-12)

The index port triggered RAV1501 on Freeze when the only evidence for a
method type parameter came from the owner of a nested builder. Both
matchers examined only the nested declaration's own arguments. They now
infer exact bounds from matching constructed owners as well. A shared
symbol contract and a .NET execution regression failed before this change.
The latter now infers the integer element of an immutable array builder
inside a dictionary and returns 42.

## Constructor closures and receiver initialization (2026-12-12)

A local function in the source declaration index captured the constructor
receiver. The .NET emitter allocated the closure during local declaration and
stored the uninitialized receiver into it. ILVerify reported UninitStack and
InitOnly. A reduced example returned 42 even with invalid IL, so the regression
checks execution and verification.

The .NET emitter now runs the existing constructor and field initialization
plan before declaring body locals. This preserves the order of field stores
relative to the base call. The portable linear body already lowers base
initialization before the body and has no equivalent early closure store.
No image format change is involved. MethodBodyGenerator is still C# only.

## Formatting across an annotated statement boundary (2026-12-12)

Expanding a freestanding macro in a local initializer could join the next
statement to the initializer. The formatter removed a trailing newline and
expected the next token to supply it as leading trivia. That token belonged
to an untouched statement, so it never consumed the pending newline.

Both normalizers keep the original trailing trivia when the last visible
token of a formatting scope carries a line break. Full-tree normalization
still computes its own whitespace. The shared regression checks LF and CRLF
with deliberately different indentation on the untouched line. This change
is independent of the runtime target and has no metadata encoding impact.

## Static factory lookup (2026-12-12)

In the Raven port of Compilation.CreateScriptCompilation, the unqualified
call `ScriptCompilationInfo(...)` bound to an instance property of type
`ScriptCompilationInfo?` and reported RAV0402 and RAV1955. All five reduced
regressions failed before the fix. The shared C# binder now considers the
same-named type when a static method cannot use an implicit instance member
as the callee. It reuses the member access type comparison and existing
constructor binding. Locals, parameters and available receivers retain priority.

The Raven factory now uses the unqualified call. The isolated compilation
input assembly emits successfully, passes ILVerify and passes all six shared
C# contracts. On .NET 11, 106 focused and adjacent tests and 4,737 bootstrap
parity tests pass. The
neoCLR case uses host references to check shared binding only. This change
does not alter metadata persistence or the target default.

## Array index evaluation in discarded assignments (2026-12-12)

A statement such as `values[index++] = item` discards the assignment result.
Its index must still yield the old value exactly once. The .NET emitter was
discarding the result of the lowered increment block, causing invalid IL in
the ported parser when merging two sets of lambda parameter attributes.
The emitter now preserves index operands for vector and multidimensional
accesses. It reuses the current generator for from-end indices as well.

The Reflection.Emit expression generator remains in C#. The portable
ArrayReceiverAndIndex path used by neoCLR already lowers the vector index as
a value. No native image or reader/writer contract changes are involved.

## Cast lookahead at statement boundaries (2026-12-12)

A parenthesized constant followed by a declaration was parsed as a cast.
The resulting type lookup reported RAV0103 on a valid field. Both parsers
now preserve the grouped name at a newline or closing brace. This also fixes
the parenthesized initializer probe recorded in the port log.

## Named string constants (2026-12-12)

The prelude port exposed RAV0171 on concatenated constant names and multiline
interpolation. The shared block binder now folds strings from constant fields
and locals before it synthesizes a runtime concatenation. This keeps explicit
calls, including String.Concat, outside constant evaluation. The binder is still
C# only. The syntax-only evaluator has no symbol lookup and is unchanged.
Both targets receive the folded literal without a new metadata representation.

## Installed .NET framework discovery (2026-12-12)

TargetFrameworkResolver and ReferenceAssemblyPaths now use the same search roots,
including the user installation under `~/.dotnet`. Enumeration scans identical
root strings once. It preserves entries from distinct pack directories, including
multiple pack versions for one framework. Unknown folder names are skipped during
discovery. Explicit malformed names still throw FormatException and missing
requested frameworks still throw InvalidOperationException.

Both implementations construct each wildcard filter once per scan. Discovery
uses whole-name matching. Direct pack lookup retains its version prefix fallback.
The existing net9.0 fallback for an empty scan is unchanged. Platform workload
validation remains separate from reference pack discovery.

## Struct constructor verification (2026-12-12)

The nested framework rank in ReferenceAssemblyPaths exposed invalid CLI base
calls in ordinary struct constructors and synthesized record struct copies.
Both worked in a runtime smoke test but failed verification. MethodBodyGenerator
now initializes value storage before field assignments or copy operations.
Explicit constructor delegation retains control of initialization. The existing
union case prelude already handles value storage this way.

## Method group inference with known inputs (2026-12-12)

Porting reference pack discovery exposed an order-dependent failure in
`paths.Select(Path.GetFileName)`. The first usable signature supplied
`ReadOnlySpan<char>` as the LINQ result, causing generic construction to fail
during .NET emission. Both implementations now compare candidate inputs against
the delegate inputs after substituting existing bounds, ignoring reference
annotations. An identity match takes precedence. The first successful inference
remains available if no identity match exists. Each attempt keeps its own bounds.

The rule applies to shared delegate inference. The neoCLR structural function
path and metadata reader and writer contracts are unchanged.

## Null-valued block results across cleanup (2026-12-10)

A statically null trailing block value was stored in an object-typed temporary,
widening the verifier stack type before a string/interface conditional return.
The .NET emitter now evaluates the expression once, discards its known-null value,
performs cleanup and materializes null when the enclosing context needs a result.
It also avoids reusing object-typed locals for statically null results. Resource
creation, body effects, disposal and captured-function behavior remain unchanged;
no cast, heap allocation or language semantic change is needed. The emitter
remains an unported C# owner. Runtime-plus-ILVerify tests cover ordinary/captured
functions and string/interface results.

## Interface coalescing CLI stack joins (2026-12-10)

Multiple common operand interfaces can make the CLI verifier choose a stack-merge
type different from the expression's bound interface type. Preserve the latter
through a typed result local in .NET emission. Source and imported interface cases
now execute and verify while preserving single evaluation and lazy/throwing
fallbacks. See [emission details](interface-coalescing-emission.md). Shared language
semantics, target metadata contracts and native image encodings are unchanged.

## Imported struct copying and init-only setter identity (2026-12-10)

The Reflection.Emit adapter port exposed `with` on a record struct imported from
another assembly. Binding incorrectly required source-record classification or a
copy convention. Nominal structs now copy their evaluated value and apply writable
instance-member updates without invoking user copy constructors. Reference-type
conventions remain separate. The shared binder/lowerer still reside in C#.

Producer/consumer tests then exposed missing `IsExternalInit` return modifiers in
imported setter calls. Route imported init setters through metadata normalization
and preserve full reflected signatures for direct as well as constructed PE
methods in both normalizer implementations. Metadata shape tests cover the modifier
and CLI primitive signature elements; runtime tests verify the actual member binds.
No syntax change, native image schema change or Reader/Writer API change is needed.
Native record emission remains an independently documented gap.

## Cold lexical invocation queries (2026-12-10)

Cold semantic queries could return a global type's constructor for `Consume(42)`
inside a type that declares or inherits `Consume` overloads. Diagnostic binding
already chose the lexical method. Available-state lookup now probes the lexical
scope before constructor shorthand and declines its shortcut when it finds a
method, allowing contextual overload resolution to supply the answer. Preserve
source-namespace declaration-completion suppression around that probe.

Regressions compare invoked-name, invocation-symbol and invocation-type queries,
cold and diagnostics-first, with direct/inherited overloads and with/without a
type collision. The shared unported C# SemanticModel owns this behavior; carry it
into its eventual Raven translation. neoCLR host-reference semantic checks cover
the same precedence without claiming native metadata or runtime validation.
No grammar, metadata-reader/writer or CLI bridge changes are involved.

## Enum completeness and runtime reachability (2026-12-10)

Covering declared enum members satisfies Raven's missing-case rules, but unnamed
underlying values still exist at runtime. Separate that completeness query from
the binder's RAV2103 reachability proof in both C# and Raven. Direct enum proofs
use numeric intervals; nullable coverage propagates that distinction, and nested
finite-domain proofs do not enumerate named fields as all possible enum values.
Reachability uses only preceding arms. The public semantic query remains a
language-completeness API, not permission to remove defensive fallbacks.

Shared regressions cover enum/nullable/tuple/union shapes, complementary patterns,
guards and arm order; .NET runtime coverage executes an unnamed value. neoCLR
host-reference semantic tests confirm the shared path. This change consumes the
existing enum-underlying-type symbol contract without changing native metadata
image readers, writers or CLI bridge encodings. Native execution is not claimed.
Validation and integration limits are recorded in the port progress log.

## Framework moniker parsing and formatting (2026-12-10)

The direct framework-record port uncovered existing C# utility bugs. Both sources
now anchor the complete input, parse compact Framework versions before Version
parsing, preserve platform/revision components and legacy netcoreapp prefixes,
and format unknown framework identities without recursive ToString fallback.
Record representation and equality remain unchanged. The shared C# tests also run
against the emitted Raven records. These are framework-identity API fixes, not
changes to language grammar, neoCLR metadata-image APIs or runtime availability.
Undefined-enum tests retain the fallback; the separate reachability fix above
removes the false warning without removing behavior needed at .NET boundaries.

## Same-name value/type method invocations (2026-12-10)

The framework-moniker translation exposed `Version.TryParse(...)` choosing a
same-named Version property too early. Extend the existing static-data identity
check to keep static and instance method candidates together for member calls.
Overload resolution selects a method before binding a value receiver. Static calls
do not evaluate getters; instance calls retain receiver evaluation, accessibility,
static-context and nullable checks. Nullable-reference normalization uses the
existing target ABI contract; nullable value wrappers remain distinct.

The shared C# binder owns this correction and is not yet ported. Regressions cover
cold/warm semantic queries, operation receivers, explicit/inferred generics,
property getter counts, fields/parameters/locals, mutable structs and invalid
receiver contexts. neoCLR-configured tests use host references for shared binding,
not native execution. Validation counts are recorded in the port progress log.
Constructor shorthand and method-group-to-function-value conversion remain
separate paths to audit; this invocation fix does not qualify those paths. The
language-reference source also feeds the website; no grammar/highlighting change
or RavenDoc generation is needed.

## Predefined-type expressions after match arrows (2026-12-10)

Match-arm recovery's expression-start predicate omitted predefined type keywords,
although primary-expression parsing accepted them. Expressions such as
`0 => char.ToUpperInvariant(text[0])` could become malformed extra arms. Both
parser implementations now admit all eighteen predefined type starters in that
predicate, which also participates in composite-cast lookahead. Existing recovery
of a missing expression before a discard arm is preserved. The 73 new shared
contracts cover both match forms and line layouts; adjacent expression/match
coverage and actual Raven component execution are recorded in the port log.
This repairs existing syntax without introducing a target distinction.

## Parameter-default binding and optional metadata (2026-12-03)

Full-library integration exposed missing optional flags and constants on six
ported constructor APIs. The reduced repro runs document diagnostics before
emission: declaration binders cannot bind default-value expressions, so traversal
cached valid literals as `BoundErrorExpression`. A later signature-completion pass
reused those errors and rejected or dropped the defaults. Type-default syntax
bypassed constant-expression binding, explaining why `= default` survived while
literal defaults disappeared.

`ParameterDefaultValueBinder` now owns parameter-default expressions on diagnostic
and semantic-query paths. It supplies the parameter's declared target type for
`default` and other contextual expressions. Signature binding retains ownership
of constant/default validation; no emitter-side metadata repair or target-policy
change is introduced. Ordinary semantic APIs continue to select the owning binder.

The six class/record query-order regressions failed on the original compiler.
The correction passes 60 focused and adjacent tests, including a direct
diagnostics-to-emission path without intervening type queries, emitted optional
flags/constants, reflective omitted-argument calls, union-case defaults and a
neoCLR-configured semantic query using host references. Both C# compiler framework
builds (.NET 10/.NET 11) pass; runtime tests execute on .NET 11. Native neoCLR
execution and native optional-value encoding are not established by these checks.

Binder and SemanticModel are not yet translated; the Raven library consumes the
corrected C# foundation. Six shared C# parity cases additionally inspect the actual
C# and Raven constructor metadata. Full-library parity results are recorded in the
[port progress log](raven-port-progress.md). There is no new syntax, grammar,
highlighting rule or website language rule, and RavenDoc generation is unnecessary.

## Absent boundary tokens and macro documentation (2026-12-03)

The macro-library regression exposed red-tree navigation returning the absent
`HashToken` before an ordinary bracket attribute. Documentation was still on the
real opening bracket, but `GetLeadingTrivia` observed the absent slot, and emitted
macro metadata lost its documentation. The same issue affected optional trailing
tokens. Both implementations must skip `SyntaxKind.None` in boundary navigation.
First-token filtering must use Width rather than FullWidth, so missing tokens with
trivia are excluded unless includeZeroWidth is requested. Actual missing tokens
still define exterior trivia and spans; this does not change parser recovery.

The same nine public syntax API contracts reproduce four failures in the original
C# and Raven implementations. The prepared C# candidate passed all nine plus 360
adjacent syntax/documentation/macro cases. Production validation is recorded in
the port progress log. The corrected Raven source awaits the next full-library
batch; the prior integration snapshot still has the reproduced defect. No syntax,
grammar, TextMate or language-service API changes are required.

## Guard capture scope and semantic-query reuse (2026-12-03)

Full-library analyzer profiling led to a reduced `let count: int = value else`
case. Its successful continuation was repeatedly rediscovered through contextual
method-group/import lookup, while the failed-match branch incorrectly saw the
uninitialized capture. The binder now restores the enclosing local lookup state
before binding that branch, then registers captures for the continuation.
`GetSymbolInfo` reuses existing local/parameter mappings and valid bound values
before contextual method-group discovery, preserving canonical symbol identity.

Twenty focused cases cover diagnostics-first/cold queries, both query orders,
existing fields with the same name, and .NET/neoCLR target selections. All twenty
fail on the unchanged seed and pass on the isolated correction; 187 adjacent
semantic/query/guard/analyzer cases also pass. The guard microprobe improved from
hundreds of milliseconds to about 0.5–1.2ms per 100 repeated queries under concurrent
build load. This is not a measured whole-build improvement. Production validation builds both compiler frameworks and passes all 207 focused
and adjacent cases against the rebuilt .NET 11 test assembly.

Binder and SemanticModel are not yet translated, so the Raven port consumes the
corrected C# foundation. No new syntax, grammar production, TextMate scope or public
cache API is introduced; language services continue using ordinary semantic APIs.
Target-configured binding tests do not establish native neoCLR execution.

## Pinned locals and event signatures during unit projection (2026-11-14)

Porting RuntimeUnitProjection exposed a shared CLI metadata bug: Cecil pinned
wrappers have the same full name as their element, so nominal unit replacement
could discard the pinned wrapper before recursive shape mapping. Both C# and Raven
now exclude TypeSpecification wrappers from nominal replacement and project their
elements through the existing array/modifier/pointer/byref/pinned cases. Regressions
cover the intermediate System.Unit and a provisional target-named local reference,
including a PE write/read round trip. Adjacent tests preserve no-result void returns,
array dimensions, external ownership, branch execution and selected unit values.
A traversal regression also exposed event signatures retaining System.Unit after
accessors had been projected. Both implementations now map EventType, with event
and indexer metadata round trips. These are emission metadata corrections, not new
syntax or native-runtime rules.


## Nullable context on implemented interface metadata (2026-11-14)

The shared reflection-loader callback tests exposed interface loss under an
enclosing NullableContextAttribute. Applying the context could wrap the interface
root in NullableTypeSymbol; the subsequent NamedTypeSymbol test then discarded it.
Both loader implementations now normalize the interface root after applying
nullable flags. Preserve nullable generic arguments, which remain meaningful.
Tests cover metadata-reader override/fallback, root flags 1 and 2, and a nullable
generic argument. This is shared CLI metadata import behavior; no native neoCLR
runtime execution or new encoding is implied.

## Constant conversion in return positions (2026-11-14)

The reflection loader's byte-valued nullable metadata helper exposed rejection of
`return 0`. Return binding checked the source type alone, losing the constant
value required for implicit narrowing. Use the existing expression conversion
classifier for explicit returns, property returns, local expression bodies,
method expression bodies and lambda return diagnostics. Trailing-expression
validation uses the same expression-aware rule. The classifier and its Raven port
already implement the value/range rules; BlockBinder and MethodBodyBinder are not
yet ported, so there is no duplicate Raven binder implementation to change.

Reduced tests reproduce rejection of 0 and 255 for byte returns under both target
selections. Preserve rejection of -1 and 256, and validate adjacent callable forms
and .NET byte return metadata/runtime values. This changes shared binding, not
neoCLR encoding. Native runtime execution is not claimed. No new syntax, grammar
production, TextMate scope or language-service node is required.

## Tuple element array allocation (2026-11-14)

The reflection-loader port allocates `(string?, TypeSymbol)[]` storage. Both
parsers previously treated the parenthesized element type as a tuple expression
and the empty suffix as indexing. Reduced parser tests reproduce this for unnamed
and named tuples. Recognize a composite type followed by an array suffix and
invocation before falling back to ordinary tuple/grouped expressions. A balanced
lookahead avoids a second speculative type parse for ordinary grouping; failed
type probes rewind their diagnostics and token position.

The existing array allocation binder, operations and portable lowering remain
unchanged. Shared parser contracts cover named/nested tuple elements and jagged
suffixes. Runtime coverage checks tuple element shape, count and default values
on .NET. Grammar and reference examples are updated; existing tuple/type tokens
require no new TextMate scopes or language-service syntax nodes. This is shared
syntax support, not evidence of native neoCLR execution.

## Assembly module replacement and lookup fallback (2026-11-14)

Porting the PE assembly/module pair exposed two shared lookup defects. AddModules
replaced the module array while retaining a cached global namespace from the old
module set. GetType used Select(...).FirstOrDefault(), so a miss in the first module
prevented a later module from resolving the type. Focused C# tests reproduce both.

Both implementations now invalidate the composed namespace when installing modules
and return the first non-null runtime-type result. Shared C# tests check namespace
identity after replacement (including null module entries) and resolution through
a subsequent module's references. Cache ownership and initialization/threading
contracts remain unchanged. These fixes apply to shared CLI import behavior, not
new neoCLR bridge encodings or evidence of native runtime execution.


## Existing deconstruction locations (2026-11-14)

The named-type importer port exposed tuple assignments to readonly fields failing
with RAV0103 for bare names and parser errors for `self.field`. Both parsers now
recognize member/indexer locations specifically in assignment deconstruction.
The shared binder delegates target validation and conversions to ordinary assignment
binding, retaining constructor-only readonly writes and source diagnostic locations.

Capture receiver/index locations before evaluating the RHS, finish conversions,
then store values in source order. Reuse mutation stabilization and existing bound
blocks/declarations/assignments rather than adding backend-specific nodes. This
binder has not yet been ported; both parser sources are updated. Match patterns
and declaration deconstruction retain their existing meaning. Existing punctuation
needs no new TextMate token rules; shared parser tests cover source preservation.
Semantic tests verify public local-symbol references instead of internal bound shapes.
Adjacent coverage also exposed missing `AnalyzeDataFlow` writes after introducing
capture blocks. The data-flow helper now reads their ordinary source-local stores,
excluding synthesized temporaries; the existing exact WrittenInside/DataFlowsOut
regression remains intact. This semantic-model implementation is not yet ported.

Validation includes readonly initialization/rejection, nullable/numeric conversions,
array index capture, receiver/setter ordering and nested/swap assignments on modern
.NET. A neoCLR portable-body regression validates shared field-store lowering only,
not native execution. The translated parser component passes 104 shared tests.


### Follow-up: concurrent semantic access

A broad adjacent run stalled in
`IncrementalBinderLifecycleTests.DocumentDiagnosticsAndSymbolQueries_ForPatternLoop_DoNotCorruptBinderLocalState`.
The captured stack shows diagnostic binding of a collection expression waiting in
`Compilation.EnterSourceDeclarationAccess`, alongside symbol queries and diagnostics
waiting on semantic access/diagnostic locks. The same test passes in isolation on
both the pre-deconstruction-fix compiler and the current compiler. This does not
establish a deconstruction regression or a resolved concurrency defect. Investigate
lock ordering under a repeated mixed-workspace workload separately; do not add a
cache or weaken synchronization to hide it. Evidence:
`/tmp/raven-deconstruction-managed-stack.log`,
`/tmp/raven-deconstruction-before-concurrency.log` and
`/tmp/raven-deconstruction-concurrency-isolated.log`.

## Indexer argument values in discarded assignments (2026-11-14)

The direct union-field helper port exposed invalid CLI code when an indexer argument
was a block expression ending in a local value. The enclosing assignment discarded
its own result, and the CLI emitter incorrectly inherited that state while emitting
the argument. A reduced Span index assignment reproduces InvalidProgramException.

Emit indexer getter and setter arguments as required values. Keep argument evaluation
and side effects in their existing order; only the enclosing result may be discarded.
Regression coverage exercises by-ref Span access and an ordinary List indexer.
The portable lowering path already calls LowerValue for each indexer argument and
requires no corresponding change. These emitter files have not yet been ported to
Raven. Validation: 219 baseline cases, the failing runtime repro before the fix,
a targeted compiler build and 230 adjacent runtime cases pass. The emitted Raven
union helpers also pass 29 shared contracts with the fixed compiler. Validation
is modern .NET CLI execution, not native neoCLR execution.

## Closed-hierarchy serialized type names (2026-11-14)

Extracting the PE closed-hierarchy reader exposed first-comma truncation of CLR
type names in the legacy compatibility attribute. Three shared cases failed:
a real constructed generic permitted subtype, a generic qualified name and an
escaped comma. Both sources now find only an unescaped outer assembly separator,
preserving nested generic and array brackets. An importer-level regression proves
the public permitted-subtype symbol retains its Int32 generic argument.

The direct Raven translation retains use-scoped stream/PE-reader disposal and the
C# exception filter; shared tests verify expected metadata failures return false
while unrelated exceptions escape. This corrects metadata interpretation without
changing closed-hierarchy language rules or either target's native representation.

## Imported namespace load recovery (2026-11-14)

The namespace port found full and named loads marking their cache state complete
in finally blocks even when metadata enumeration threw. The next lookup then
returned a silently incomplete namespace. Two focused regressions fail before the
fix. Both sources now record completion only after success, always clear loading
state and wake waiters, and allow retry through the existing module interning
cache. Shared coverage also retries a failure during assembly completion after a
type has already been registered, proving that the type is not duplicated.

The namespace's qualified name is computed once per load instead of repeatedly
walking parents for child lookups. This is a local reduction of repeated work,
not a measured end-to-end performance claim. Module-declaration and primitive
selection policies remain explicit provider-owned contracts, with .NET default.

## PE method port identity and lookup review (2026-11-14)

The direct translation initially dropped the C# GUID interpolation format from
provider declaration keys, changing their exact spelling. The shared metadata-key
contract failed against Raven; explicit `ToString("N")` restores parity. This was
a translation defect, not a change to Raven language semantics. Preserve the
explicit out-parameter NotNullWhen annotation as well as generated method visitors.

Both implementations now read a reflected method's return type once when checking
IsAsync, retaining Task/Task<T> classification and avoiding symbol resolution.
Five return-shape cases pass before and after the local cleanup. More substantial
interface-signature and lookup-key caching remains a documented profiling
candidate with identity, lifetime and lazy-completion constraints.

## Imported init-only method classification (2026-11-14)

Preparing the PE method port exposed duplicated constructor logic: the containing-
type overload reported an init-only setter as PropertySet, while the explicit-owner
overload recognized InitOnly. Centralize the rule in PEMethodKind and port it to
Raven. A regression fails for the first constructor and passes for the second
before the correction. The shared helper uses the full IsExternalInit modifier
metadata name rather than accepting any type with that short name. Shared tests
cover the ordinary/operator/accessor classifications and a foreign-name modifier.

## Reference equality across compatible types (2026-11-14)

The imported-parameter port exposed rejection of object? != DBNull.Value. Both
binary-operator implementations required identical reference types. They now admit
standard reference conversions in either direction after user-defined operator
lookup. Nullability wrappers still use their underlying reference representation;
boxing/user-defined conversions do not enable this fallback. Four runtime cases
and two shared lookup cases fail before the correction; two rejection controls
already pass. A matrix covers base/derived classes, two interfaces, implemented
interfaces and unrelated sealed types. The correction belongs to shared operator
semantics, with runtime identity implemented by each target's representation.

## Inherited interface sequence members (2026-11-14)

Porting PEPropertySymbol exposed rejection of a sequence/property pattern over
IList<CustomAttributeTypedArgument>. Binding and emission looked for Count and
Item on one declaration, missing Count inherited from ICollection<T>. A shared
SequenceCollectionMembers helper, maintained in C# and Raven, includes inherited
interface properties while preserving direct concrete-class lookup. Both sequence
binding paths and CLI emission consume it. Eight reduced IList/IReadOnlyList
matching and required-declaration cases fail before the correction. This restores
documented sequence behavior; no new syntax or target exclusivity is introduced.
The binder/emitter owners are not yet ported; the helper and property importer are.

## Source type-parameter visitors (2026-11-14)

Reviewing the imported generic-parameter port exposed SourceTypeParameterSymbol's
direct call to DefaultVisit in both C# and Raven. That bypassed VisitTypeParameter
overrides, unlike imported parameters. Route both Accept overloads through the
type-parameter callback. Shared tests cover method/type owners, result/non-result
visitors and preservation of default fallback. The two specialized-dispatch cases
fail before the fix; default-only visitors already behave correctly.

## Nested conversion-container metadata lookup (2026-11-14)

A shared test exposed that PE-file conversion-container lookup lost nested types
while reflection fallback found them. Reconstruct the declaring-type chain with
CLR nested-name separators in both maintained implementations. The file-backed
case fails before the fix in both C# and emitted Raven; the reflection case passes.
Afterward both preserve top-level/nested container identity and ordering. This is
a host metadata lookup correction, not a new conversion or language feature.

## Nested lambda instance capture (2026-11-14)

PEMetadataAssemblyState's nested Lazy factories exposed incorrect initialization
of a child closure's source receiver: the emitter stored the parent closure object
as if it were the original source instance. Separate capture code also treated an
ordinary escaped `@self` parameter as that receiver. Four reduced runtime cases
fail before the correction: implicit field access, implicit and explicit instance
calls, and an escaped parameter captured by a returned lambda. Resolve existing
receiver captures through the incoming frame chain and load declared parameters
by symbol identity rather than special-casing their spelling.

## Nameof in constant patterns (2026-11-14)

Porting PEMetadataAssemblyState exposed a missing constant-pattern parser case:
`typeName is nameof(ExtensionAttribute) or "ExtensionMarkerNameAttribute"` was
rejected even though nameof is already a compile-time string expression. Add its
keyword and expression node to the existing constant-pattern admission checks in
both parsers. Four shared parser regressions fail before the fix, covering a bare
nameof, logical combinators and a nested property pattern. Runtime coverage checks
both matching and nonmatching strings through `is` and match expressions.

## Intermediate source base headers (2026-11-14)

Full compiler-port integration exposed RAV0307 on SynthesizedMainMethodSymbol's
IsStatic override. A reduced multi-file hierarchy reproduced the failure: an
intermediate source class without the requested member still had its provisional
Object base during override lookup. The failed intermediate override could then
leave the leaf getter nonvirtual. Resolve the intermediate header before walking
its bases, using existing declaration guards without binding member bodies.

Twelve focused cases cover tree order, leaf-first semantic queries and field
initializers that reference derived declarations; three failed before the fix.
Separate .NET execution cases verify dispatch through root, intermediate and
interface references. This corrects shared foundational semantics; native neoCLR
execution is not claimed. SemanticModel is not yet translated, so the bootstrap
implementation is the sole source owner at this stage.

## Generic lookahead length (2026-11-14)

Porting the extension-property grouper exposed NameSyntaxParser's arbitrary
20-token lookahead cutoff. Valid named-tuple dictionary keys were parsed as
expressions instead of generic arguments. Remove the cutoff in both sources;
closing angle brackets and existing recovery boundaries still terminate the scan.
Shared tests cover long named tuples, nested generics, function types, unterminated
lists and expression/statement boundaries. The syntax model and grammar are unchanged.

Validation: 633 syntax baseline cases; long-generic regressions reproduce the
failure before the fix; 22 parser contracts pass against emitted Raven. The
translated extension-property helper also emits successfully with the corrected
bootstrap parser. Evidence: artifacts/compiler-port/generic-lookahead and pe-extprops.

### Function-type parameter names: resolved (2026-11-14)

The exploratory input `F<(first: int, second: int) -> int>` exposed a separate
source-preservation problem: CreateImplicitFunctionType discarded tuple NameColon
nodes while converting the parameter list. The existing language specification
explicitly forbids function parameter names. Both maintained parsers now report
RAV3600 on the original name-colon span and retain the name, colon and comments as
skipped trivia on the preceding delimiter. Tuple-valued parameters retain their
own element names. The function parameter list no longer inherits a singleton
error intended for standalone tuple types.

Validation: 99-case baseline; four failing source-retention regressions before the
fix; 27 shared parser contracts against emitted Raven. Tests verify full text,
diagnostic counts/spans, nested generic arguments, later parameters and valid named
tuple elements. The syntax model remains unchanged; language-service diagnostics
and source positions come from the compiler. Evidence:
artifacts/compiler-port/function-type-names. Modern .NET host validation only.

## Unavailable PE conversion shortcuts (2026-11-14)

The parameter-conversion port exposed a shortcut reporting true/None for every
pair absent from its primitive widening table. SemanticModel interpreted that as
a proven rejection and never reached full conversion classification. Regressions
for string-array covariance, string-to-interface conversion and character policy
all failed before the fix. Both C# and Raven helpers now return false for unproven
pairs; identity, known numeric widening and object conversions keep their scores.
This does not add language conversions or bypass the compilation's character mode.

Validation: 33 baseline cases; three failures before the fix; 42 shared helper
cases against emitted Raven; 3,797 C# parity cases; 133 adjacent conversion and
semantic-model caching cases. Evidence: artifacts/compiler-port/pe-conversions.
Grammar and highlighting are unchanged. Language services receive the correction
through the compiler-owned semantic model; native neoCLR execution is not claimed.

## Imported accessor visibility union (2026-11-14)

The PE accessibility port exposed properties with private getters and public setters
being reported as private. The old mapper preferred the first accessor. Extract
PEAccessibility and compute the union of getter/setter and add/remove accessibility
in both C# and Raven. Protected and internal are incomparable and combine as
protected internal; missing accessors contribute no visibility. Individual accessor
symbols and access checks retain their own visibility.

Validation: 68-case baseline; six property/event regressions fail before the fix;
16 shared reflection cases pass against emitted Raven; 86 adjacent/import cases
pass, including a Raven consumer assigning through a public setter with a private
getter. Event binding already checks the selected accessor separately. Evidence:
`artifacts/compiler-port/pe-access/logs`. Grammar/highlighting are unchanged; the
compiler's imported symbol accessibility supplies language-service consumers.

## Distinct initializer lambda ordinals (2026-11-14)

After correcting lexical ownership, both lazy-cache initializer callbacks executed
the first callback body. SourceLambdaSymbol only enumerated method-owned lambda
locations and assigned ordinal zero to every type initializer. C# and Raven now
enumerate the owning symbol's declaration references, accumulating offsets across
declarations and matching source-tree identity as well as source position. This
keeps separate initializer bodies distinct, including equal offsets in different
partial files. Existing method/nested-lambda naming conventions are retained.

Validation: 17-case symbol baseline; two shared name regressions fail before the
fix; 12 symbol cases pass against emitted Raven; 112 focused compiler cases pass,
including runtime separation of two initializer bodies. All six original Raven
cache contracts now pass. Evidence: `artifacts/compiler-port/initializer-names/logs`
and `artifacts/compiler-port/doc-entry-cache/logs`.

## Lexical ownership of initializer lambdas (2026-11-14)

Porting the lazy documentation cache exposed FieldAccessException when its factory
lambda read a captured primary-constructor parameter. Initializer binding used the
owner type's enclosing type as the lambda's containing type, leaving top-level
initializer closures at namespace scope. Initial binding, contextual replay and
lambda type-parameter setup now use the owner itself when it is a named type.
This retains private-member access and generic type context without widening field
accessibility or rewriting the Raven port. The shared binder has not yet been
ported; no duplicate Raven binder exists to update. Grammar/highlighting are
unchanged, and semantic-model consumers receive the corrected lambda ownership.

Validation: 96-case baseline; all three reduced ownership cases fail before the
fix and pass afterward; 99 focused symbol/runtime cases pass. The original cache
port no longer throws FieldAccessException, exposing a separate duplicate-lambda-
name issue to fix next. Evidence: `artifacts/compiler-port/doc-entry-cache/logs`.

## Optional parameters before variadic parameters (2026-11-14)

The emitter port exposed RAV0317 for an optional argument followed by a params
collection. ProcessParameterDefault now excludes variadic syntax from the required-
parameter ordering check, covering both params and the trailing ellipsis marker.
Ordinary required parameters still cannot follow optional ones. The binder is
shared by targets and has not yet been ported to Raven. Regression cases cover
omitted, expanded and named calls and ParamArray/default metadata on modern .NET.
No grammar or highlighting change is needed; language services use the same
compiler parameter validation.

Validation: 440-test overload-resolution baseline; both variadic regressions fail
before the fix with RAV0317; 90 focused cases pass after the fix, including both
runtime regressions and the required-parameter negative control. The first control
fixture used an unreferenced top-level function whose signature was not bound;
placing it on a class exercises declaration validation. Evidence is retained under
`artifacts/compiler-port/doc-emitter/logs`.

## Documentation code/link precedence (2026-11-14)

Two shared regressions found link classifications inside complete one- and two-
backtick inline code spans. The link scanner now skips matched code spans before
looking for a link opening, in both C# and Raven. Existing code-formatted link
labels remain links, and unmatched backticks do not suppress later links. Ten
shared cases pass against both implementations; the language server consumes the
corrected spans through its existing semantic-token mapping.

## Nullable-reference conversion operator discovery (2026-11-14)

Porting documentation extractors exposed RAV1503 for `(string?)attribute` where
attribute is XAttribute?. Operator discovery inspected nullable wrappers rather
than the underlying declarations. Discover candidates on the underlying reference
types, retaining the original annotated types for applicability and overload
selection. The imported-operator runtime regression failed before the correction.
Source- and destination-owned nullable operators are also tested with null input.
The classifier is shared by targets and has not yet been ported to Raven; the
Raven extractor uses the corrected bootstrap implementation. Validation: 94-case
conversion baseline, failed-before imported cast, and 179 passing focused
conversion/documentation cases after the fix. Nine emitted-Raven extraction
contracts also pass. No parser, grammar or language-service surface changed;
the public semantic model now reports the selected conversion correctly.

## Empty Markdown front matter (2026-11-14)

The sidecar writer emitted a valid empty metadata block when no entries survived,
but the parser began searching one character past its closing marker. A shared
round-trip regression failed with the delimiters still in the body. Search from
the opening newline and accept an empty metadata block in both C# and Raven.
Body whitespace, malformed-header fallback and case-insensitive metadata keys are
preserved. Nineteen shared sidecar contracts pass against both implementations.

## Structural Function getter identity (2026-11-14)

Shared contracts for named and structural owners failed because the synthesized
Function property's getter reported MethodKind.Ordinary. Set PropertyGet in both
source versions. Keep getter association, result identity and runtime binding
unchanged; no new target capability or syntax is introduced. Both contracts pass
against C# and emitted Raven, with adjacent native-function binding tests on .NET.
The macro port also makes its nullable documentation capture explicit, preserving
Raven's established stricter null-flow semantics and implementation-doc fallback.

## Synthesized Program static class shape (2026-11-14)

A source regression exposed IsStatic=true with IsAbstract=false on the implicit
Program owner. Supply the static flag and canonical Object base to SourceNamedTypeSymbol
in both C# and Raven. The source regression and shared component contracts now
verify static, abstract, closed and implicit identity together. EntryPointServices
replaces the concrete Compilation dependency without changing startup policy.

## Class field initialization before base construction (2026-11-14)

Entry-point symbol parity exposed a default ImmutableArray during a base-constructor
callback into SourceMethodSymbol.Parameters. Reduced explicit and primary class
constructor tests reproduced the underlying compiler bug: a base virtual call saw
zero instead of the derived field initializer value. Move class initialization
before base construction in the .NET emitter and portable plan, sharing the ordering
policy. Preserve same-type delegation, value-type zeroing and lifecycle block order.
Existing emitted Raven dependency snapshots require recompilation to acquire this
fix; changing new source alone cannot repair their constructor bodies.
Validation: 34-test constructor baseline; both reduced cases fail before the fix
with actual zero versus expected 42; 119 focused constructor and entry-point cases
pass afterward. Portable-plan admission is covered on the .NET host; native
execution is not claimed. No syntax, grammar or highlighting change is needed;
the website language reference now states the initialization order.

## Entry-point array rank (2026-11-14)

A .NET source regression failed because Main(args: string[,]) was accepted as
an entry point. Validate rank one alongside String element identity and RefKind.None
in shared C#/Raven signature analysis. Existing async and Result startup behavior
is retained behind EntryPointServices. Result lookup failures are explicitly
nullable and carry NotNullWhen(true), but Raven intentionally does not use that
metadata for nullable-flow refinement; both implementations use null-safe checks.
This preserves the established stricter Raven rule rather than introducing implicit
flow narrowing during the port.

## Union declared-case lookup (2026-11-14)

Two regression tests showed that declared-case precedence and canonical-definition
fallback depended on concrete PEUnionSymbol identity. Use the existing public
UnionSymbol.DeclaredCaseTypes contract for both paths before variant fallback,
removing the redundant PE lookup helper. C# and Raven preserve ordinal matching
and generic projection; failed lookup outputs now explicitly annotate null.
Shared contracts plus imported and generic union execution validate the change.
No language syntax or target runtime representation changes.

## Alias wrapper forwarding (2026-11-14)

Four regression cases failed against the C# implementation before porting fixes:
aliases lost logical-module identity, field ref-kind/association, method association
and property definition/member metadata through default interface members.
Forward those contracts explicitly in both source versions, including declared
index parameters, explicit property implementations, mutability and extension
status. Eleven shared C# tests pass against both C# and emitted Raven wrappers.
This repairs semantic API behavior without changing alias syntax or introducing
a distinct runtime identity for aliases.

## Extension-property port findings (2026-11-14)

A new property construction contract failed before the fix: constructing a
SynthesizedExtensionPropertySymbol created a new definition and discarded its
original-definition link, documentation provider and declared recovery type.
Construct the existing wrapper around the definition and rebound accessors in both
sources. Keep these identity-bearing symbols as classes.

The translated IsIndexer check also exposed missing nullable numeric relational
support. Four runtime tests failed before the fix: mixed comparisons reported
RAV0024, while paired comparisons produced bool? and failed conversion to bool.
Correct shared lookup in C# and Raven and .NET emission, testing null/non-null
pairs, mixed operands in both directions, decimal, unsigned, numeric promotion,
NaN and once-only left-to-right evaluation. A dedicated shared operator contract
also verifies ordinary Boolean result identity and retained lifting flags.
Raven's val/internal-set spelling is used for the restricted accessor setters;
its nullable function type replaces the C# documentation Func without changing ABI.


## Catalog loader translation and nullable resources (2026-11-14)

The direct `using var stream = GetManifestResourceStream(...)` translation hit
Raven's deliberate rejection of nullable use resources. Preserve the established
rule: guard the possibly missing stream, then acquire the disposable scope in
both sources. Failed catalog lookup now explicitly annotates its null output with
NotNullWhen(true), replacing the C# default! suppression. Shared tests exercise
all embedded catalog groups, missing names/namespaces, concurrent access and the
service-backed resolution path. No syntax or runtime semantics were changed.


## Port finding: resource project inputs and snapshot preservation (2026-11-14)

Raw resource items were absent from evaluated project state. Carry their names,
paths and access into emission, with shared C#/Raven resource-info value records.
End-to-end project tests initially emitted no resources on both .NET 10 and .NET 11:
Solution.WithCompilationOptions reconstructed ProjectInfo without newer fields.
Use its immutable WithCompilationOptions/WithVersion methods instead, preserving
both resources and the pre-existing generated-files output path. The focused
snapshot test now locks both fields. The missing-file build test also exposed stale
CurrentEmittingMethod state: resource I/O failures were misleadingly wrapped as
failures of the last constructor. Clear that context after metadata generation;
provider exceptions retain their original type and driver I/O handling can report
them and clean temporary files. A focused emission regression locks this behavior.
Track resource files and metadata for
incremental builds; report unsupported .resx conversion rather than dropping items.
No Raven syntax changed. Workspace and driver implementations are still C#;
the resource descriptor and project resource record are present in both languages.

## Port finding: managed resource emission (2026-11-14)

The projection catalog relies on an embedded JSON resource, but Raven emission
had no managed-resource path. Add ResourceDescription in both source languages
and .NET EmitOptions/PE support, preserving payloads through the final Cecil
rewrite. Keep the native backend explicit: resource options must be rejected
before consuming providers until native storage/loader support exists. Project
item/driver wiring is covered by the subsequent project-resource slice above.


## Port finding: reflected projection signature identity (2026-11-14)

Two focused tests failed before correcting framework projection formatting.
Nested generic signatures lost the nested member name and attached every argument
to the outer name; rank-one non-vector arrays were rendered like ordinary vectors.
Both sources now preserve declaring levels and their argument ownership and emit
`[*]` for non-vector rank-one arrays. Keep these .NET reflection tests alongside
catalog integration checks; this fixes internal identity, not Raven syntax.


## Port finding: extension-receiver substitution (2026-11-14)

Five focused contracts failed before correcting SymbolExtensions substitution:
union/intersection constituents, structural tuple elements and callable signatures
retained generic parameters, and explicit nullable ABI projection was lost.
The C# and Raven helpers now delegate structural reconstruction to the existing
TypeSubstitution/callable contracts and preserve the original nullable projection.
Keep .NET nominal tuple coverage beside neoCLR structural-shape coverage; a host
execution of the latter is not native-runtime validation. No syntax change or
language-service highlighting change is involved.


## Port finding: character constant conversions (2026-11-14)

Numeric evaluator parity review exposed omitted System.Char handling. A shared
contract and five source-level cases failed before the correction: numeric casts
from/to characters were rejected as constants, and `(char)65536` missed RAV0374.
Both implementations now treat characters as unsigned 16-bit storage and normalize
character inputs before System.Convert floating/decimal operations. Checked
out-of-range casts diagnose overflow; unchecked casts wrap. Keep the existing
GraphemeChar conversion restrictions in their owning classification layer.


## Port finding: callable storage and async shapes (2026-11-14)

A delegate's by-reference parameter cannot use value-parameter variance. Shared
signature validation now checks ref kinds and invariant underlying storage,
ignoring only reference annotations. Callable compatibility also uses the
existing Task/ValueTask result utilities. Source-level execution found concrete
ValueTask targets losing their shape to inferred Task returns; contextual async
binding and replay now retain the selected shape. Keep contract-level negative
cases alongside source diagnostics and actual callback execution.

## Port finding: specificity and framework identity (2026-11-14)

Shared specificity contracts caught skipped argument occurrences when two
arguments reuse one bound expression, and false framework classification from
short namespace display strings. Consume each matching BoundArgument once and
check namespace ancestry for Delegate/MulticastDelegate, Span/ReadOnlySpan and
read-only collection inference. The latter also repairs missing array evidence
for System.Collections.Generic.IReadOnlyCollection/IReadOnlyList. Both source
implementations carry the corrections. Keep target callback-result policy in
services and handle absent OriginalDefinition explicitly.

## Port finding: expression-tree identity (2026-11-14)

Name-only checks accepted unrelated `Expression<T>` classes as expression trees.
The shared C#/Raven ExpressionTreeTypes helper now recognizes the framework
namespace and generic metadata shape, including alias handling. Binding,
conversion classification, overload resolution, semantic callable lookup and
lowering use the same check. This corrects accidental behavior rather than
introducing a Raven-specific conversion rule. Preserve source diagnostics and
shared symbol contracts for lookalike types alongside valid expression-tree
runtime coverage.

Raven should stabilize the meaning of its language before the compiler is
ported to Raven. The current C# compiler will be the behavioral reference for
that port, so its syntax and semantic behavior must be dependable enough to
distinguish an intentional language rule from an implementation accident.

This is not only preparation for self-hosting. The current compiler is a
product in its own right and should provide a great command-line, build, and
editor experience. A future port is not a reason to defer correctness,
recovery, diagnostics, or responsiveness.

Stabilization does not mean preserving every current behavior or avoiding
breaking changes. Raven is still free to revise syntax and semantics. It means
that changes are deliberate, documented, consistently implemented, and covered
by tests across full and incremental compilation.

> **Current nullability decision:** Raven no longer performs nullable-specific
> flow refinement. A nullable expression remains `T?` until an explicit pattern,
> conversion, conditional access, or suppression produces another static type.
> Earlier null-flow entries in the chronological progress record below document
> superseded implementation work; they are not the current language contract.

Familiarity and interoperability are the default when established C# and .NET
conventions carry observable meaning. Raven may intentionally diverge in source
semantics where that produces an idiomatic Raven model, but its .NET ABI must
preserve the platform convention so consumers do not need Raven-specific
knowledge to interpret a public contract.

That ABI commitment does not delegate ownership of the type system to C#.
Raven's semantic types, source projections, patterns, and analysis rules form a
Raven-native model whose runtime representations remain compatible with the
CLR. Stabilization must test both sides of that boundary: the Raven meaning
must be internally consistent, and its imported/emitted metadata projection
must be conventional. Unified nullability is a defining example of this split.

The review criteria, current divergence inventory, and emitted-IL policy are
recorded in [.NET conformance, Raven divergences, and emitted
IL](dotnet-conformance-and-divergence.md). A mismatch should remain listed there
as a gap until it is fixed or earns an explicit Raven rationale with interop
evidence.

## Return paths in discarded conditional match arms (2026-11-14)

Full Raven integration at `4e8aa9b78` failed with RAV0175 in the translated lexer's
ReadCharacterLiteralValue method. A reduction to a returning conditional inside a
match-arm block reproduced the failure with the current bootstrap compiler.
Binding correctly retains explicit returns, but converting the branch to a
discarded statement appends synthetic unit tails. Last-bound-expression checks
therefore incorrectly considered the method endpoint reachable.

ControlFlowWalker now analyzes discarded ordinary and pattern conditional
branches through their source statements, sharing the existing match-arm branch
walk. Both branches must terminate; a genuine fall-through still reports a missing
return. The walk retains condition evaluation, return/jump collection and cached
bound facts for ordinary expressions. This corrects SemanticModel endpoint
analysis and missing-return diagnostics without altering parsing or runtime
representations. SemanticModel is not yet ported; the Raven lexer remains a direct
translation without a compensating return or other workaround.

Focused tests cover ordinary `if`, `if let`, a reachable fall-through control and
observable .NET execution of both branches and alternate match arms. The original
extracted lexer function is checked without changing its control flow. Shared
analysis applies to both targets; neoCLR fault-flow semantic tests run on the .NET
host and do not claim native neoCLR execution. The 35-case baseline, both compiler
framework builds, 66 focused cases and 56 adjacent flow cases pass after the fix.

## Coalescing assignment through value-parameter references (2026-11-14)

Executing the method-group inference port exposed invalid code for
`constraintFailure ??= candidateConstraintFailure`, where constraintFailure is an
out parameter containing a nullable record struct. The assignment guard wrapped a
BoundParameterAccess in BoundDereferenceExpression even though parameter access
already loads the ref/out value. This produced two indirect reads and failed JIT
validation. Three reduced runtime regressions reproduce the same failure with
nullable integers through ref/out parameters; existing local/reference storage
cases continued to pass.

The binder now uses the parameter value access directly for the null guard while
retaining the by-reference assignment destination. Non-parameter reference storage
keeps its explicit dereference. Tests check observable values, skipped RHS work
and repeated assignments rather than instruction sequences. This is a shared
bound-tree correction; .NET runtime behavior is tested, with no native neoCLR
execution claim or target encoding change. The binder has no Raven source
counterpart yet; the translated inference code remains unchanged and exercises
the corrected bootstrap compiler. All 30 adjacent coalescing/assignment runtime
cases and all 16 method-group inference contracts against emitted Raven pass
after the fix.

## Params enumerable metadata identity (2026-11-14)

The params inference port exposed a broken fallback for enumerable symbols that
lack the canonical special-type tag. Comparing the containing namespace's default
display text with `System.Collections.Generic` fails because the default format
shows only `Generic`. Two shared regressions failed in both C# and emitted Raven
for direct and inherited enumerable interfaces; wrong-namespace controls passed.

ParameterCollectionTypes now checks the namespace chain and metadata name directly
in both sources. Existing special-type recognition, rank-one arrays, nullable
collection unwrapping and argument inference remain intact. This is shared symbol
recognition used by both targets, with no new language syntax, target capability
or CLI bridge representation. Component validation runs on .NET; it does not
establish native neoCLR execution. Evidence is under
`artifacts/compiler-port/params-inference`. All 20 shared contracts pass against
the emitted Raven helpers after the fix, together with 3,148 C# parity cases and
84 adjacent params/overload cases, including emitted-call coverage.

## From-end index normalization (2026-11-14)

Formatting ReturnTypeCollector during the source port exposed a token-boundary
bug: SyntaxNormalizer turned `items[^1]` into `items[^ 1]`. Raven requires adjacent
from-end prefixes, so reparsing the formatted text produced diagnostics and lost
the index expression. Four shared regressions reproduced the failure for literal
and variable operands, range endpoints and standalone indexes; the binary-XOR
control already passed.

Both normalizers now preserve adjacency specifically after the caret owned by an
IndexExpressionSyntax. Binary caret operators retain ordinary operator spacing.
The existing language rule is unchanged; this fixes formatter output rather than
adding a new syntax or target capability. The shared tests check token and syntax
shape preservation as well as clean reparsing. Component evidence is under
`artifacts/compiler-port/normalizer-index` on the modern .NET host.
The 24-case baseline, all 29 adjacent C# normalizer tests and all 16 shared
boundary tests against the Raven normalizer pass after the fix.

## Inherited interface reachability in overload ranking (2026-11-14)

The overload conversion-ranking port exposed an incomplete interface traversal.
The initial AllInterfaces check included inherited interfaces, but the subsequent
breadth-first search followed only Interfaces edges. For Child : Parent where
Parent implements IContract, the C# regression expected distance two and observed
int.MaxValue (unreachable).

Both implementations now traverse class bases and directly declared interfaces,
with a visited set and breadth-first ordering. Direct declarations remain one
edge away; competing paths use the shortest distance and cyclic interface graphs
terminate. Class-only distance, conversion score ordering and descriptive log text
are preserved. This repairs a shared symbol-graph query; conversion applicability
and target-owned encodings remain unchanged. It does not establish comprehensive
C# overload-resolution conformance or native neoCLR execution.

## Fixed-length arrays survive Self substitution (2026-11-14)

Porting RuntimeSelfTypes exposed a loss of array shape: reconstructing an array
with a substituted Self element passed its rank but omitted FixedLength. A shared
C# regression expected a length of 12 and observed null before the fix; the
ordinary rank-two case already passed. Both implementations now forward the
fixed-length annotation along with rank when creating the substituted array.

This preserves existing semantic type information without changing Self target
availability, marker identity or runtime encoding. The shared test exercises the
compiler on .NET, not native array storage. See `artifacts/compiler-port/runtime-self`
and the runtime-contract/neoCLR bridge notes for the validation boundary.

## Non-constructed collection inference (2026-11-14)

A focused regression test discovered during the type-inference matcher port
reproduced a NullReferenceException when a named parameter with null
ConstructedFrom was compared with an array. The collection-interface recognition
helper dereferenced that optional property without a fallback.

Both maintained implementations now use the parameter type itself when no
constructed definition is available, matching neighboring shape queries. The
matcher can continue without evidence instead of crashing; later conversion and
applicability checks retain responsibility for rejecting incompatible arguments.
The shared regression verifies the result and unchanged empty inference bounds.
This correction is shared across output targets and does not change the language's
collection or generic-inference rules. Evidence: `artifacts/compiler-port/type-matcher`.

## Prefix negation survives normalization (2026-11-14)

The inference-matcher port exposed a formatter defect: `if !condition` became
`if!condition`. Inside a conditional expression this adjacency can trigger macro
parsing, so formatting changed syntax rather than just whitespace. Four focused
keyword/negation tests failed before the fix.

Both C# and Raven normalizers now separate a word token from a following prefix
operator. The rule uses the parsed operator role, preserving adjacent macro
invocations and postfix suppression. Shared tests reparse the output and compare
syntax/token shape for `if`, `while`, `return`, macro calls and postfix suppression.
This is shared syntax behavior, independent of the output target; no language
rule, grammar or macro precedence change is introduced.

The five-case baseline passes. After the fix, all 11 shared normalizer contracts
pass against Raven, all 24 adjacent normalizer tests pass, and the combined
C# parity run passes 3,010 cases. Both compiler frameworks build. Evidence:
`artifacts/compiler-port/normalizer-unary`.

## Discarded trailing conditionals in statement blocks (2026-11-13)

The exhaustiveness evaluator port exposed a trailing `if` / `else if let`
inside a statement match arm that incorrectly required a value-compatible pair
of branches and a final `else`. The parser deliberately represents trailing
conditionals as expressions so value-bearing blocks can use them. Binding must
respect the enclosing statement context instead of imposing expression-result
requirements on these branches.

The shared binder now propagates discarded-value context through conditional
branches, retaining pattern-local scope and restoration. Value-bearing
conditionals keep their existing requirements. Semantic-model caches retain
an invocation's intrinsic return type even when its result is discarded.
Three runtime cases failed before the correction; regression coverage checks
both branch execution and null-input fallthrough. Additional semantic-model
cases query invocation types before and after diagnostics. The final focused
run passes all 77 regression and adjacent conditional, match-statement and
increment/decrement cases on .NET 11; the compiler builds for .NET 10 and 11.

This correction belongs to shared binding for .NET and neoCLR output targets;
the binder has not yet been ported. Validation executes on modern .NET and does
not establish native neoCLR execution. Syntax and highlighting are unchanged;
editor clients receive the correction through public semantic APIs.

## Numeric fallback honors guaranteed guards (2026-11-13)

When a numeric pattern cannot be represented as static intervals (for example,
a range with variable endpoints), the fallback searches for a catch-all arm.
It previously required that arm to have no guard, overlooking `when true` even
though normal coverage traversal treats it as guaranteed. Use the existing
BoundNodeFacts.MatchArmGuardGuaranteesMatch predicate in the fallback too.
Maintain the correction in both C# and Raven NumericPatternCoverage and preserve
the ignore-catch-all option. Constant-false guards remain non-covering.

This is shared exhaustiveness semantics, not a target representation change.
The extracted algorithm and the public semantic-model regression cover the
correction; native neoCLR execution is not established by these .NET tests.
No syntax, grammar or highlighting change is required. The focused guard case
failed before the correction. Afterward, 26 numeric contracts pass against both
implementations, along with the variable-range/true-guard source regression,
244 adjacent cases and 2,830 C# parity cases.

## Pattern-coverage port: iterators and record collections (2026-11-13)

The nested union-pattern coverage translation exposed two shared binder defects.
A trailing match was given the method's enumerable return type before its yield
arms had been bound. Discover enclosing iterator syntax before deciding whether
that match is an implicit return. Yielding arms remain statement control flow,
with ordinary iterator element typing and execution order.

A generated record copy constructor introduces another one-argument overload.
When no common parameter type exists, collection argument contextual typing must
also recognize collection-builder targets, not only arrays and dictionaries.
This permits a spread collection to construct an ImmutableArray-valued record
inside a captured local function without an authored temporary conversion.

These are corrections to existing semantics, with no new syntax or highlighting
rules. Both output targets use the shared binder; no separate neoCLR binder fix
is needed. Runtime regression evidence is .NET-only and does not qualify native
collection builders or iterator execution. The binder has not yet been ported to
Raven; its fixes enable the direct Raven coverage source without workaround syntax.

Validation: all three reduced runtime cases failed before the fix. Afterward,
59 focused iterator, collection-builder and collection-inference cases pass on
.NET 11; the compiler builds for .NET 10 and .NET 11.

## Method-shaped macro member identity (2026-11-13)

Shared lowering tests exposed another syntax-wrapper identity assumption. The
method-shaped lowerer selected the authored Expand from one member enumeration
but tried to exclude it from a subsequent enumeration using reference equality.
Fresh wrappers retained that authored method beside the generated executor entry
point. Compare the immutable green node and position instead, in both maintained
C# and Raven implementations. Shared tests require exactly one public Expand in
the generated class and preserve the authored body in its renamed helper.

This changes macro host lowering, not output-target policy or syntax. No separate
neoCLR lowering implementation needs the correction; native macro-host execution
remains unqualified. Eleven new shared method-lowering cases pass against both
implementations, including the failing-before duplicate-method regression. Three
existing .NET macro-reference integration cases also pass.

## Nested block values in lambda binding (2026-11-13)

The method-shaped macro lowering port exposed a shared binder defect: a
conditional branch ending in `ordinal++` inside a lambda was bound as unit,
producing RAV1503 instead of its integer value. FunctionExpressionBinder treated
every block it received as a lambda body and discarded mutation-expression
results. Restrict that statement-context handling to the actual lambda body;
nested blocks retain ordinary expression semantics. Prefix increment has the
same regression coverage, verifying the old versus updated values at runtime.

This is a shared binding correction, independent of output representation. The
Raven binder has not yet been ported; its eventual translation must preserve this
distinction. Existing source-language semantics, grammar and editor highlighting
are unchanged. Native neoCLR execution is not established by the .NET tests.

Validation: 21 existing focused cases passed before the fix; both new mutation
cases failed before it. After correction, core builds for net10.0/net11.0,
24 increment/conditional/block cases and 2,766 C# parity cases pass. Whitespace
formatting and diff checks pass. No RavenDoc generation was run.

## Contributed macro-token cancellation (2026-11-13)

The token-information port's shared contracts found that expansion-provided token
metadata returned directly after normalization, without observing cancellation
requested during expansion. The equivalent streamed-token checks already passed.
Both C# and Raven cores now check cancellation before publishing normalized token
metadata and before returning the completed stream snapshot. Requested cancellation
continues to propagate; optional provider failures retain their existing fallbacks.

This is compiler tooling behavior, independent of the program output target. No
source-language rule, highlighting grammar or target runtime representation changes.
Regression coverage includes pre-cancellation, expansion metadata, last-token
providers and empty streams, alongside provider fallback and normalization cases.
The original C# metadata case failed before the fix.

## Catch-context rethrow discovered during macro fragment port (2026-11-13)

The translated fragment service exposed a rethrow gap: bare `throw` emitted a
null exception rather than rethrowing the current exception. The syntax model
previously required an operand, and parser, binder and emitter assumed one. The
same spelling also appears in translated `ConstructedNamedTypeSymbol` cleanup.

The syntax and bound statement now carry an explicitly nullable operand in both
C# and Raven sources. Bare throw is valid only inside a lexical catch body, not
inside a nested function or finally; invalid contexts report `RAV1029`. A newline
terminates bare throw. The syntax factory supports the operand-free form, walkers
and rewriters preserve it, and the public throw operation has no exception child.
The ordinary CLR path emits rethrow after required cleanup.

Suspending catches retain `ExceptionDispatchInfo`, capturing before filters can
reassign a named exception local. Filtered unnamed catches receive an internal
capture. Suspending finally lowering also preserves dispatch state instead of
throwing the saved exception object again, fixing loss of original stack frames.
Native exception handling remains a separate capability gap documented in the
CLI bridge notes; the C# async lowerer and emitter are not yet ported.

Async validation also exposed state-machine attribute lookup mixing host and
metadata reflection types. Constructor selection now matches the one-System.Type
parameter signature within the attribute's own context.

Validation: required build without RavenDoc generation, targeted net10.0/net11.0
core builds, 84 focused/adjacent runtime and semantic tests, 21 generator tests,
and 12 shared fragment contracts against the emitted Raven component. Regression
cases assert original exception identity and stack frames, filtered handlers,
suspending finally, cleanup, invalid lexical contexts and nullable operation
shape. Generated C# and Raven outputs were refreshed. Full compiler-port and
native-runtime parity are not established by these component tests.

## Source enum relational-pattern emission (2026-11-13)

The full Raven compiler integration build reached `TupleStorageLayout.Describe`
then failed when emitting comparisons against source-defined `SpecialType` enum
members. `Comparer<T>` reflection cannot enumerate members when `T` is still an
emission-time type builder. The .NET emitter now maps the comparer definition's
methods onto that constructed type, retaining ordinary reflection for completed
runtime types. This fixes the compiler rather than rewriting the Raven port's
patterns. Syntax, binding and source-language comparison rules are unchanged.

Runtime regression coverage checks signed and unsigned 32/64-bit enum storage,
unsigned values above the signed range, strict/inclusive comparisons, composed
patterns and nullable inputs (including null). The C# emitter has not yet been
ported to Raven; there is no second emitter implementation to patch. The portable
backend does not use reflection-based comparer construction; its current limited
relational-pattern support is a separate native capability gap, not evidence of
native runtime parity. This fix also applies wherever the CLI bridge selects the
same .NET emission path, but validation here executes on modern .NET only.

Follow-up discovered while constructing the fixture: the current lexer rejects
`UL` literal suffixes, and an unsuffixed `9223372036854775808` is diagnosed as
out of range. The runtime fixture supplies wide unsigned values through its C#
harness to isolate enum comparison behavior. Review unsigned literal support
against the documented Raven literal rules in a separate stabilization slice.

## Macro statement-position identity (2026-11-13)

Expansion incorrectly compared red-node object references when checking whether
a freestanding macro occupied a statement or namespace-member position. Syntax
traversal and parent-property access can produce different wrappers for the same
green node and position. Shared expansion tests reproduced rejection of a valid
statement expansion as `RAVM022` in the C# reference. Compare immutable syntax
identity and position in both implementations; do not require red-node interning.
The same correction applies to namespace-member carrier recognition. Tests also
retain rejection of actual expression/statement category mismatches.

## Macro argument diagnostic recovery (2026-11-13)

The ported validator contract exposed an unsafe assumption in both sources:
rejection of expression-header arguments dereferenced `ArgumentList`, which is
absent for that carrier. Choose the parenthesized list location when available,
then the expression argument, then the invocation for recovery. Shared tests
validate `RAVM012` and the exact expression span with and without a body. Normal
macro descriptor normalization and language acceptance rules are unchanged.

## Integer constant zero and enum operators (2026-11-13)

The direct `MacroSemanticValidator` translation exposed rejection of
`(targets & actualTarget) == 0`. Restore the C# foundational conversion from
integer constant zero to an enum, including nullable destinations and argument
binding. Preserve ordinary semantic types for integer expressions; the
expression-aware conversion path supplies the constant value. Enum operator
binding uses that same conversion contract instead of an ad hoc numeric cast.
Character and floating-point zero are not integer-zero enum conversions.

Native-sized integer constants exposed a second gap: predefined arithmetic was
missing from `BoundBinaryOperator`, causing CLR operator methods to be selected
and blocking constant evaluation. Update the C# and Raven operator implementations
together. The .NET emitter and portable body planner also accept folded native
integer constants instead of failing on the boxed value. Evaluate native constants
only within the range representable on both
32- and 64-bit runtimes, leaving pointer-width-dependent shifts to runtime.
The binder and compilation conversion implementations remain in C# until their
porting slices; no Raven-side cast workaround is introduced.

Semantic regression cases exercise .NET and neoCLR target policies using host
metadata; runtime tests execute on modern .NET only. Shared operator contracts
exercise both C# and translated Raven implementations. Evidence is recorded under
`artifacts/compiler-port/macro-validation/` and
`artifacts/compiler-port/native-enum-operators/`. This does not establish native
neoCLR execution. No new syntax or highlighting rules are introduced; semantic
queries use the shared compiler conversion and operator contracts.

## Macro loader image freshness and missing dependencies (2026-11-13)

Shared `MacroReference` tests failed in both C# and Raven when a plugin file was
atomically replaced: a fresh content-cache entry and load context still returned
the previous path-cached CLR image. Load the current file bytes through a stream
for the main plugin and its dependencies. References retain their existing
snapshots; new references with changed cache identities see new images. This
also makes file-loaded provider `Assembly.Location` empty, documented in the
[managed plugin lifetime contract](../raven-macros-library.md#managed-plugin-image-lifetime).
The reference's display path and resolver input remain the original path.

A second shared failure exposed the default `ImmutableArray<string>` dependency
field in image-only load contexts. Enumerating it during a missing dependency
request threw `NullReferenceException`. Initialize it to `Empty` in both sources
so normal assembly-resolution failure reaches the caller. These are managed
compiler-host fixes, not new Raven syntax or target-runtime semantics. Regression
evidence is under `artifacts/compiler-port/macro-reference/`, including failing
C# and Raven runs before the fixes.

## Normal-form params overload specificity (2026-11-13)

Porting `MethodMacroExecutorAdapter` exposed a false ambiguity in
`Expression.Call(instance, method, UnaryExpression[])`: both `Expression[]?`
and `IEnumerable<Expression>?` overloads were applicable, but specificity
comparison skipped the normal-form `params` argument because argument mapping
had placed it in the separate collector list. Restore that single array to the
comparison when it implicitly converts to the collection parameter. Once a
better conversion target is found, inheritance distance must not reverse it;
array covariance is not a class-base-chain relationship.

The fix belongs to shared overload resolution, with no target policy change.
The resolver has not yet been ported to Raven; the Raven adapter consumes the
corrected compiler without a cast workaround. Regression coverage checks the
selected imported method for positional and named arguments with both target
configurations and runs an emitted expression-tree call on modern .NET.
Native neoCLR execution is not claimed. Validation passes the 440-test overload
suite before and after the fix, 113 focused/adjacent tests including the runtime
regression, and both compiler-core framework builds. The reduced regression
failed with RAV0121 under both target configurations before the fix. Evidence
is recorded under `artifacts/compiler-port/method-macro-adapter/`.

## Value-type collection pattern emission (2026-11-13)

Porting conditional-attribute facts exposed invalid programs for list patterns
over `ImmutableArray<TypedConstant>`, both in ordinary methods and iterators.
The emitter stored the collection struct directly into an interface-typed local
without boxing. Whole-pattern captures could also use that interface local
instead of the original value. The shared CLI emitter now adapts value receivers
for interface access, uses direct value receivers where the struct itself exposes
count/indexer members, and retains the original value for whole captures.

Eight reduced runtime cases failed before the fix while eight existing whole-
capture tests passed. Coverage now includes empty/populated immutable collections,
property captures, `if let`, `let ... else`, iterator bodies, whole captures and
structs with direct count/indexer members. The additional direct-struct test found
that guarded declaration parsing still disabled whole-pattern designations.
Both parsers now allow whole captures when the declaration has an `else` clause;
shared syntax tests cover sequence and positional patterns. Existing pattern
tokens and highlighting remain sufficient. The actual conditional-attribute port
passes all eight shared tests after rebuilding with the fixed compiler. The
combined validation passed 177 C# cases and both shared syntax cases against the
Raven parser; core builds passed for net10.0 and net11.0. The emitter is not ported
yet; the fix is in the maintained C# bootstrap implementation
used to compile Raven, with no workaround in the Raven source. No native neoCLR
execution is claimed. Evidence: `artifacts/compiler-port/value-collection-patterns/`.

## Reflected attribute constructor and enum identity (2026-11-13)

Reflected attribute import previously selected the first constructor with the right
argument count, then fell back to an unrelated constructor when none matched. Both
C# and Raven now compare the actual metadata constructor's declared parameter types
against symbol parameter types. Boxed argument runtime types do not determine the
overload; a missing or unresolvable signature yields no imported attribute instead
of inventing a constructor association. Reflected enum constants now retain
`TypedConstantKind.Enum`, including array elements and named arguments.

Five new shared cases failed before the fix. Final validation passes 67 C# tests
(including adjacent attribute binding, PE symbol and emission coverage) and all
10 shared reflected-factory tests against Raven. Both framework builds pass.
The implementation belongs to the reflection importer used for .NET metadata and
CLI bridge inputs; native neoCLR loading was not executed. Evidence:
`artifacts/compiler-port/pe-attribute-semantics/`.

## Attribute bitwise constant storage (2026-11-13)

Porting `AttributeDataFactory` exposed a shared constant representation defect.
The old Int64 accumulator overflowed for UInt64 high-bit inputs; only Int32
results were narrowed back to declared storage, leaving Boolean, narrow enum and
unsigned results boxed as Int64. Both C# and Raven now fold bit patterns without
losing unsigned high bits, then restore Boolean or the precise signed/unsigned
integral storage type. Enum results retain their enum type and constant kind.
Checked operator flags do not introduce overflow for bitwise operations.

The new 39-case shared matrix covers all eight enum storage widths, signed and
unsigned 32/64-bit primitives, and Boolean AND/OR/XOR. Before the fix, 27 cases
failed. Final validation passed 105 C# tests (including adjacent attribute
binding/emission tests) and all 48 shared factory cases against Raven. Both C#
framework builds passed. This is a shared semantic constant correction, upstream of target
metadata encoding; both targets consume the same compiler path. Native neoCLR
execution is not claimed. Evidence: `artifacts/compiler-port/attribute-bitwise/`.

## Constructed field-only property binding (2026-11-13)

The unreachable-code optimizer port also exposed getter emission for private
stored properties on nested/constructed receiver types. The backing-field lookup
recognized direct source properties but did not follow the constructed property's
original definition. It now follows the source storage policy and returns a field
projected onto the constructed containing type, preserving generic field types.
The same projection is used by constructor-only auto-property writes; nullable
lookup outputs explicitly advertise successful non-null results.

Reduced nested cases failed before the fix. Coverage includes non-generic and
generic enclosing types, plus generic storage reads and writes with reflected
field types. Final validation passes 119 focused/adjacent checks and 124
record/primary-constructor checks. The complete Raven optimizer emits and passes
all 13 shared contracts. Both compiler framework builds pass. Evidence is retained
under `artifacts/compiler-port/unreachable-optimizer/`. This is common binder behavior;
no parallel Raven binder exists yet and no native neoCLR execution is claimed.

## Deeply nested helper emission (2026-11-13)

Porting the unreachable-code optimizer exposed a missing member-builder failure
for a helper nested inside its private analysis class. The reduced non-generic
cases failed with and without inheritance; diagnostics were otherwise clean.
The CLI generator enumerated namespace members and only one level of type
members when registering builders. It now uses the existing recursive type
lookup, registering deeper source types before emitting method bodies. This
preserves the source hierarchy instead of flattening the Raven port to avoid
the failure. Generic-container regressions also exercise substituted helpers.

Evidence is retained in `artifacts/compiler-port/unreachable-optimizer/`:
`nested-baseline.log` records both reduced failures; `validated-adjacent.log`
passes 91 focused/adjacent checks, including all four generic/inheritance
combinations. Compiler builds pass on .NET 10 and .NET 11. The larger Raven
optimizer emission check is recorded separately with its port. No syntax changes,
new target policy, native execution claim or RavenDoc generation is involved.
The code-generator implementation is not yet ported; no parallel Raven emitter
exists to update at this stage.

## What must be stable before a port

A compiler port should begin only after these properties hold for the language
surface needed to write the compiler:

- A full parse and an incremental parse of the same text produce equivalent
  syntax, trivia, missing tokens, and diagnostics.
- Incomplete and malformed source produces useful diagnostics without throwing,
  hanging, or silently abandoning later declarations.
- One-shot and incrementally updated compilations produce the same declarations,
  symbols, types, conversions, diagnostics, and operations.
- Semantic answers do not depend on whether diagnostics, hover, completion, or
  another semantic query happened first.
- Public semantic APIs agree with compiler diagnostics and the behavior used by
  lowering.
- A broken declaration does not invalidate unrelated declarations. This
  includes macro declarations.
- Every accepted construct either binds and lowers according to a documented
  rule or produces a direct diagnostic.
- The core type, conversion, overload-resolution, flow-analysis, and pattern
  rules needed by compiler code have conformance tests.

These are correctness boundaries. Implementation language, internal class
layout, and the exact cache representation are not.

### Bootstrap soundness gates

Three semantic areas are explicit gates for porting compiler code:

1. **Overload resolution and generics.** Candidate construction, inference,
   constraints, conversion ranking, ambiguity, and selected symbols must agree
   across ordinary binding, public semantic queries, and incremental edits.
2. **Control-flow analysis.** Reachability, abrupt completion, joins, definite
   assignment, return analysis, and loop ownership must be conservative and
   internally consistent for every construct used by compiler code.
3. **Unified nullability contracts.** Reference and value nullability must use
   the same Raven semantic model while importing and emitting the correct .NET
   ABI annotations. Static `T?` identity, conversions, dereference checks,
   generic substitution, and explicit pattern bindings must agree across source
   and PE symbols and through `TypeInfo`.

Nullability is primarily a type-system and .NET-boundary soundness gate, not
the preferred domain model for compiler code. Raven code should normally
eliminate nullable states with patterns and project meaningful absence or
failure into `Optional`, `Result`, or a domain union. Stabilization therefore
prioritizes sound imported/emitted contracts, a single static semantic answer,
and explicit unwrapping paths. It must not reintroduce contextual null-state
caches in binders, public semantic APIs, or the language server.

A serious unresolved inconsistency in one of these areas blocks a trusted
bootstrap even if the affected program happens to emit runnable code.

## Bootstrap compiler and port boundary

The current C# compiler is the bootstrap compiler and must become a trusted
reference implementation before a Raven compiler port starts. The port must
not be the first compiler-shaped Raven workload. Raven-written libraries,
macros, tools, generators, and reduced binder/semantic workloads should first
exercise the compiler-writing subset and establish that the C# compiler can
compile it reliably.

Future port failures must be distinguishable between a bootstrap-compiler
miscompilation, an error in the Raven-authored compiler, and an unspecified
language rule. Keep deterministic compiler-shaped fixtures and, once a second
implementation exists, run differential tests over public diagnostics, symbol
and operation shapes, emitted metadata, and observable runtime behavior. Exact
internal lowering or instruction sequences are not the compatibility oracle.

### Porting phases and defect feedback

The initial Raven implementation is a port of the C# compiler, not an
independent redesign. Its first objective is trustworthy behavioral parity at
stable component boundaries. That does not mean mechanically translating
known defects, severe structural problems, accidental coupling, or recovery
paths that have already proved unsound. Keep a porting ledger that identifies
which behavior is contractual, which implementation detail is temporary, and
which known defect must be removed rather than inherited.

Use the following feedback rule whenever porting exposes a problem:

- If the C# bootstrap compiler is wrong, reduce the failure, add a focused test,
  and fix the C# implementation first. Port the corrected behavior rather than
  teaching the Raven implementation to agree with a bug.
- If the language rule or public compiler contract is unclear, settle and
  document it, then make both implementations agree with that decision.
- If only the Raven implementation is wrong, keep the C# result as the oracle
  and add differential coverage before correcting the port.
- If the problem is structural, define the boundary and invariants that should
  replace it. Migrate the C# implementation when its structure affects
  correctness or makes it an unreliable oracle; otherwise avoid reproducing
  the structure in Raven while retaining equivalent public behavior.

Port one coherent component or boundary at a time. Bring its focused tests
with it, including diagnostics, symbols, operations, metadata shape, and
observable runtime behavior as applicable. Run the C# and Raven
implementations against the same fixtures whenever both can execute the
boundary. Tests are part of the ported contract, not a final activity after
all compiler code has moved. Port Raven-authored test programs and test
infrastructure gradually where doing so does not remove the independent C#
oracle; preserve shared inputs and expected results so the two compilers can
still be compared directly.

Components should be replaceable gradually behind explicit interfaces or
data contracts. If a subsystem such as code generation can consume the stable
bound or lowered representation independently, introduce the Raven version as
an alternative implementation and compare it before making it the default.
The same approach applies to parsers, analyzers, metadata readers, lowering,
and other separable passes when their inputs and outputs are sufficiently
stable. Do not require a flag-day rewrite of the entire compiler.

During this parity phase, prefer direct and reviewable translations. Local
idiomatic Raven constructs are welcome when they are obviously equivalent,
well tested, and reduce risk, but broad cleanup or architectural invention
should remain limited. Public compiler API contracts are a separate boundary:
the [pre-bootstrap adoption plan](../api/result-shapes.md) may introduce
`Optional`, `Result`, and unions through the existing C# implementation before a
source port begins. Once a port starts, those already-established contracts are
part of the oracle rather than port-time cleanup. Broader internal reshaping
still belongs in a distinct idiomatic cleanup phase after the Raven compiler
agrees with the C# implementation.

## Project-system boundary

Workspace projects must remain constructible without MSBuild. The workspace
API owns the host-independent project, document, reference, option, and
diagnostic model; MSBuild is a production adapter over that model rather than
the model itself. Single-file execution, tests, custom hosts, and future project
systems must be able to provide equivalent inputs directly.

The MSBuild integration should nevertheless behave like normal .NET tooling:
standard targets and reference conventions, reliable incremental inputs and
outputs, design-time build support, and diagnostics that identify the owning
project and source. Add equivalence tests that load the same project through
MSBuild and direct workspace construction and compare documents, references,
options, target framework, and resulting diagnostics.

## Stabilization levels

### Crucial before porting

Fix behavior that could make the current compiler an unreliable reference:

1. Parser totality and recovery.
2. Full-versus-incremental syntax equivalence.
3. Declaration and symbol isolation after errors.
4. Query-order-independent semantic binding and caching.
5. Definite assignment, nullability, control flow, and return analysis.
6. Conversion and overload-resolution consistency.
7. Pattern binding and exhaustiveness across every supported type family.
8. Ordinary and macro declaration parity.
9. Removal of reachable `NotImplementedException` and generic exception paths
   from syntax and semantic APIs.

Nullable signature metadata now includes the conventional non-null context on
emitted source types, while explicit nullable positions retain their transform
flags. This preserves Raven's strict source model for both .NET reflection and
Raven metadata consumers. PE symbols now project flow-direction attributes on
method returns and parameters, including their typed constructor arguments.
Applying those contracts to Raven's call-site null-state transitions remains a
separate flow-analysis slice.

### Improve in the current compiler, without necessarily blocking a port

Some work makes this compiler substantially better but can proceed in parallel
with later porting:

- Replace whole-string editing and avoid substring allocation in source and
  parsing paths.
- Broaden incremental parsing beyond the most common node categories.
- Consolidate duplicated binder and constraint logic.
- Complete less frequently used public API conveniences.
- Improve cache granularity, memory use, cancellation, and concurrent query
  performance after correctness is locked down.
- Replace internal recovery fallbacks with clearer result types and telemetry
  where the fallback is already semantically correct.

The obsolete local table in `LocalScopeBinder` has been removed. It was never
populated with valid symbols and duplicated the lexical ownership already held
by `BlockBinder`; the remaining binder now serves only as a forwarding scope
boundary for semantic queries.

These items should not be ignored. They simply should not delay a port when
their behavior is specified, tested, and can be preserved or improved during
the port.

### Suitable for the port or after it

Changes tied primarily to implementation structure can be made while porting:

- Translating binder and lowering components with behavior-preserving Raven
  structure and only small, clearly equivalent idiomatic improvements.
- Replacing C#-specific helpers with Raven-native abstractions when the
  replacement is local, test-backed, and does not obscure parity.
- Rearranging internal types and pass boundaries without changing observable
  behavior.
- Porting generators after their generated contracts are stable.
- Replacing cache implementations while retaining the same snapshot and query
  semantics.

Broader idiomatic cleanup belongs after the corresponding Raven component has
reached parity and remained stable. The port must not become the first test of
what the language means, and cleanup must not make parity failures difficult
to attribute.

### Idiomatic absence in a Raven-authored compiler

A Raven port should not mechanically preserve C#'s internal use of `null`.
Expected absence should normally use `Optional`, recoverable failure should use
`Result`, and closed compiler states should use unions. This makes the compiler
exercise Raven's own flow, pattern, and exhaustiveness model and avoids carrying
ambiguous nullable state into Raven-native component boundaries.

The .NET boundary remains distinct. Metadata, reflection, and interoperable
public APIs should continue to honor platform nullability and ABI conventions,
including nullable references where the underlying .NET contract uses them.
Adapters at those boundaries can project a nullable platform result into an
idiomatic Raven carrier for internal use; they should not falsify the external
contract merely to eliminate `null` from its signature.

This does not require Raven-designed Compiler APIs to expose nullable C# shapes.
`Optional`, `Result`, and custom Raven unions are ordinary .NET ABI types and can
be consumed from C#. Under the pre-bootstrap adoption plan, APIs owned by Raven
can begin using those carriers through the existing C# implementation when they
express the outcome more precisely; platform projections should retain
nullability only where it is part of the underlying contract. See
[Raven-native Compiler API result shapes and pre-bootstrap
adoption](../api/result-shapes.md).

## Findings from the current implementation

The following are implementation findings, not conclusions drawn only from the
language specification.

### Code audit map

These are the first implementation seams to revisit. The list is not intended
to imply that every file must be rewritten before porting.

| Area | First places to inspect | Concern |
| --- | --- | --- |
| Incremental syntax | `Syntax/SyntaxTree.cs`, `Workspaces/InfoTypes/DocumentInfo.cs` | Fragment replacement, diagnostic preservation, and full-parse equivalence |
| Parser recovery | `Syntax/InternalSyntax/Parser/LanguageParser.cs`, `Syntax/InternalSyntax/Parser/Parsers/*` | Reachable throws, missing-token construction, recovery boundaries, and fragment coverage |
| Source snapshots | `Text/SourceText.cs`, `Text/TextLineCollection.cs` | Whole-string edits, substring readers, incomplete APIs, and snapshot identity |
| Contextual binding | `Binder/BlockBinder.cs` | Target-type-sensitive cache identity and query-order dependence |
| Semantic query orchestration | `SemanticModel.cs` | Specialized fast paths can bypass contextual binding and publish different symbols by query order |
| Declaration validation | `MemberSignatureDeclarationPass.cs`, `Binder/TypeParameterInitializer.cs`, declaration binders | Repeated initialization paths must share one idempotent validation result |
| Recovery during binding | `Binder/BlockBinder.Statements.cs`, `Binder/BlockBinder.MemberAccess.cs`, `Binder/MethodBodyBinder.cs` | Broad exception suppression and binder fallbacks |
| Public type information | `TypeInfo.cs`, `Binder/BlockBinder.cs`, `Binder/BlockBinder.Statements.cs` | Agreement between static nullability diagnostics, explicit pattern bindings, and semantic APIs |
| Overload resolution | `OverloadResolver.cs`, `Binder/BlockBinder.MemberAccess.cs` | Generic method groups, inference, ambiguity, and conversion ranking |
| Pattern semantics | `BoundTree/BoundIsPatternExpression.cs`, pattern binding in `Binder/BlockBinder.cs`, `CodeGen/Generators/ExpressionGenerator.Patterns.cs` | Binding, flow, exhaustiveness, and lowering agreement |
| Symbol contracts | `Symbols/Constructed/*`, `Symbols/Source/SourceModuleSymbol.cs`, `Symbols/PE/PEModuleSymbol.cs` | Reachable incomplete lookup and construction APIs; duplicated structural substitution across constructed wrappers |
| Macro declarations | `Compilation.LocalMacros.cs`, macro declaration and binding paths | Signature/body isolation, diagnostics, and ordinary declaration parity |

### Incremental syntax diagnostics must remain equivalent

`SyntaxTree.WithChangedText` reparses a fragment and replaces the old node.
Incremental updates now retain diagnostics produced by that fragment parse,
discard stale diagnostics owned by the replaced syntax, and shift unaffected
diagnostics after the edit. Green-node replacement preserves unchanged
subtrees. This corrected earlier paths that attached an empty diagnostic set
and rebuilt unaffected siblings after a successful partial reparse.

The workspace uses `WithChangedText`, so equivalence remains a correctness
requirement even when an independent full-parse diagnostic lane could hide a
compiler defect in the editor. Incremental syntax tests now compare exact tree
shape and diagnostics with a full parse for representative valid, incomplete,
repair, shifted-diagnostic, and macro edits. The matrix should expand
alongside parser recovery coverage.

### Some malformed declarations can still throw

Constructor declarations with a missing block or expression body now produce a
missing block and a targeted diagnostic, then continue parsing later
declarations. This replaced a generic exception in the parameterized
constructor path and silent acceptance in the parameterless path.

Type-only declaration patterns now use the syntax model's optional designation
instead of manufacturing a designation containing `None` tokens. The remaining
parser exceptions are guarded construction and dispatch invariants; mutation
coverage exercises the relevant directive, operator, relational-pattern, and
macro boundaries so that no user edit reaches them.

Semantic recovery now also treats object-initializer syntax as a queryable
expression boundary. Token deletion can temporarily detach an initializer from
an object construction; `GetTypeInfo` and `GetSymbolInfo` return an error result
instead of reaching the binder's unsupported-expression invariant. When the
initializer is attached to a valid construction, its type information projects
the constructed type and its symbol information remains empty. A focused
token-deletion matrix covers both diagnostics-first binding and direct semantic
queries across representative flow and pattern syntax.

### Target-sensitive binding uses contextual cache identity

Target-typed expression binding now caches every expression form by syntax and
target type. This replaces the manually enumerated syntax-kind allowlist, which
could omit wrappers or newly added expressions and make the first requested
target type affect later semantic answers.

Focused permutation tests bind the same parenthesized expression under
different target types in both orders. Additional binding context beyond target
type, such as expression-return policy, still needs an explicit identity audit.
Workspace coverage now also changes a collection expression's contextual array
element type from `int` to `long` and back, alternating cold and
diagnostics-first queries. The converted collection type must follow every
snapshot without retaining the previous target.

### Broad exception suppression can hide semantic differences

Ordinary and macro declarations now have focused coverage proving that a broken
body retains its valid signature, does not invalidate a valid sibling, and
confines body diagnostics to the broken declaration. The ordinary-function
coverage includes an incremental workspace edit.

Macro isolation also includes declaration-level generic errors. An unknown
type parameter in one macro's constraint clause leaves both authored macro
symbols queryable, keeps the broken macro invocation resolved to its
declaration, and permits a valid sibling to compile and expand. The constraint
diagnostic is published without a downstream `RAVM010`, independent of whether
diagnostics or semantic symbols are requested first.

`if` expression branches now always use their dedicated local-scope binders;
the previous broad exception fallback to the enclosing binder could silently
change lookup and diagnostic behavior.

Missing-return, unreachable-code, and let-else validation now consume the
control-flow result directly instead of suppressing every exception and
silently dropping the secondary diagnostic. Body errors remain ordinary bound
error states, so they do not prevent the walker from reporting independent
flow diagnostics.

The control-flow walker now models unconditional `loop` statements,
literal-true `while` statements, reachable `break` exits, `unsafe` blocks,
`finally` execution, and exhaustive match statements with abrupt arms
explicitly. In particular, a completing `finally` preserves the completion
state of the associated `try` and `catch` clauses, while an abrupt `finally`
makes the whole statement abrupt. Match flow evaluates exhaustiveness from
already-bound match facts and stays conservative for missing coverage, guards,
and completing arms. Focused tests cover these rules through public control-flow
analysis, missing-return diagnostics, let-else validation, macro declarations,
and bodies that already contain binding errors.

This is the first flow-semantics slice rather than a complete flow model.
Definite assignment, public nullability state, broader constant-expression
loops, nested expression-level abrupt flow, and broader join behavior remain to
be stabilized. Boolean logical negation is now folded by the shared constant
evaluator, so `while !false` has the same completion semantics as
`while true`.

### Removed nullable-flow experiment

Raven no longer carries or publishes nullable-specific flow state. The former
implementation history is available in version control, but it is not part of
the stabilization contract. A nullable receiver remains `T?` after every direct
null check. Only an explicit pattern binding, conversion, conditional-access
result, or suppression expression produces a different static type. See
[Nullability and absence](../../lang/nullability.md).

### Control transfers have one expression-context policy

`return` and `throw` are useful non-completing expressions. Expression blocks
project their `return` and `throw` items as expression statements, and abrupt
paths do not contribute a value to type joins. Bare expression-form `return`
has an implicit `unit` payload.

`break` and `continue` remain statement-only loop control. They report
`RAV1902` and `RAV1903` from expression blocks even when a lexical loop exists.
Focused parser, semantic, macro-body, analyzer, and runtime tests cover the
projection, diagnostics, reachability, and lowering policy.

Abrupt-expression classification now unwraps parentheses and conversions and
recognizes an `if` expression as abrupt when both branches are abrupt. Control
flow applies that classification to local initializers, so a declaration whose
initializer returns on every path makes the enclosing endpoint unreachable in
both cold and diagnostics-first semantic queries.

### Local initialization and `out` assignment are distinct rules

Raven locals must be initialized where they are declared. An initializer-less
local reports `RAV0166`, so there is no intermediate local state for a separate
use-before-assignment diagnostic to analyze. The unused `RAV0165` descriptor was
removed rather than presenting a rule the compiler never reported.

Two declarations with the same name in one lexical scope report the binding
error `RAV0167`. This is distinct from shadowing a declaration in an enclosing
scope, which remains the configurable `RAV0168` warning. Treating a same-scope
duplicate as ordinary shadowing leaves lookup and symbol ownership ambiguous
and is therefore not suitable recovery for a bootstrap compiler.

`out` parameters are different because the caller supplies their storage. The
callee must assign each `out` parameter on every normal exit. The focused
conformance matrix covers straight-line exits, `if` joins, exhaustive and
non-exhaustive matches, return and throw arms, and terminating versus breakable
loops. Match joins use bound exhaustiveness facts, while proven non-terminating
loops reuse ordinary control-flow completion.

During the macro lookup port, assigning the symbol returned by a call hid
the call's write to the ambiguity flag. Both analyzers now evaluate the
right operand before recording a write to a parameter or its by-reference
storage. `ConditionalOutTests` checks direct calls and both positions of a
short-circuiting call.

### Constructed and module symbol queries are total

Array and tuple symbols now answer nested-type and member queries through their
projected runtime types instead of throwing. Tuple symbols
also expose projected element names alongside the underlying `ValueTuple`
members and follow the ordinary non-generic `Construct()` contract. Source and
metadata modules project an assembly namespace to their own namespace
constituent by metadata path, returning `null` when that module has no such
constituent.

The remaining unsupported construction member is confined to the error-type
sentinel, which is not a constructible named type. New public symbol families
should receive the same no-throw query coverage as part of their introduction.

The obsolete anonymous alternative-type symbol family has since been removed.
Raven unions are nominal union symbols, including the `System.Union<...>` carriers used
by ad-hoc union syntax; branch inference never synthesizes a separate union type.
This follows the familiar tuple projection model: syntax maps to a standard
runtime generic type, and the semantic model exposes that constructed named type.

Bound-tree walkers now delegate expression and statement dispatch to the
generated visitor contract. This removes a manually maintained type allowlist
that silently ignored newer expressions and threw when the general `Visit`
entry point received an ordinary non-block statement. Walker traversal hooks
remain explicit, but dispatch completeness now evolves with the bound model.

Nullable symbol member queries now follow the same decorator rule as the rest
of unified nullability. `GetMembers` projects the underlying declared members
for nullable reference and value types alike, matching `LookupType` and
`IsMemberDefined`; CLR wrapper/base representation does not replace the Raven
semantic surface.

The diagnostic factory no longer carries the obsolete untyped
`MemberAccessOnUnit` overload. That overload survived removal of the associated
language restriction and could only throw; all diagnostic construction now
requires a descriptor.

The unused `TypeParameterConstraintCollector` prototype was also removed. Its
clause-name matcher was never implemented and no declaration path called it;
active declaration binders use the complete analyzer and pre-index constraint
clauses by `TypeParameter.Identifier.ValueText`.

### Generic overload resolution has explicit gaps

Overload resolution now constructs open generic method-group candidates when
their type arguments can be inferred from the target delegate parameters. The
constructed signature participates both in outer generic inference and in the
final delegate conversion, so calls such as `Apply(21, Identity)` consistently
resolve both methods. Conversion ranking still uses coarse fallback scores in
several cases, and the remaining generic inference forms need a conformance
matrix before they can be treated as stable language rules.

The method-group matrix now also covers a constrained generic transform passed
to a separately generic higher-order function. Inference constructs both
methods, preserves the transform's `struct` constraint, and publishes the same
selected symbols when diagnostics or symbol information is requested first.
An incompatible inferred transform now carries its structured constraint
failure through the outer overload resolution instead of silently accepting
the call. Workspace coverage edits the argument from a satisfying value type
to a violating reference type and back, requiring both diagnostics and the
contextually constructed method symbol to update.

Dependent source constraints now have the same acceptance/rejection invariant
as their emitted-metadata counterparts: `TDerived: TBase` accepts
`<Base, Derived>`, rejects the reversed construction with the constrained method
as a candidate, and is independent of diagnostics-versus-symbol query order.

Lexical function lookup now retains an overload set per name rather than a
single last-declared function. This matters at the higher-order boundary:
generic and non-generic namespace-function overloads passed as a method group
remain visible together, and the compatible generic transform is selected for
`Apply(21, Convert)` in either declaration order. Namespace-member promotion
uses signature identity for the same reason instead of collapsing overloads
through broad symbol equality.

Repeated inferences for the same method type parameter now have an
argument-order invariant. Given a base value and a derived value,
`Choose<T>(T, T)` widens the inferred bound to the base type regardless of
which argument appears first; it no longer keeps a derived first bound and
then rejects the base argument during applicability. The same rule applies
when Raven's partial explicit type-argument form fixes trailing parameters:
ordinary namespace-function calls preserve the open method until invocation
resolution combines those fixed arguments with the inferred leading bounds.
Explicit arguments do not live in the mutable inference map, so widening an
inferred bound cannot rewrite a call-site type argument.

Constraint clauses are declaration contracts rather than optional binder
hints. A clause naming an undeclared type parameter reports `RAV0360` for
namespace functions, type members, function expressions, and macro declarations;
it is never silently discarded by whichever declaration path runs first.
Metadata methods whose constraints refer to a containing type parameter are
also covered at the constructed-symbol boundary. Both applicability and the
public method type-parameter constraint view substitute the containing type's
arguments, so `GenericContainer<object>.Coerce<string>` is accepted while the
inverse `GenericContainer<string>.Coerce<object>` is rejected.
On rejection, the invocation publishes that method as an overload-resolution
candidate and retains the constraint diagnostic; it does not degrade into an
ambiguity or a missing-name result. This keeps IDE inspection useful even when
an explicit constructed metadata call is invalid.
Workspace coverage now edits such a call from valid to constraint-invalid and
back. Diagnostics-first and symbol-first queries must both discard the stale
constructed method, publish the invalid candidate while broken, and restore
the newly constructed valid symbol after the edit.

Source-to-PE round-trip coverage now constructs the same generic type and
method on both sides of emit and requires equal hashes and symbols. This found
two projection inconsistencies rather than an overload bug: in-memory PE
modules could lose both their scope name and containing-symbol edge, and source
generic methods incorrectly placed documentation-ID double-backtick arity in
`MetadataName`. The CLI stores generic method arity in the signature, so Raven
now keeps `MetadataName` identical to the emitted method name.

The broader open-to-constructed symbol path remains a stabilization risk.
`ConstructedNamedTypeSymbol`, `SubstitutedMethodSymbol`, and
`ConstructedMethodSymbol` form a wrapper chain whose containing symbols, type
parameter owners, constraint substitutions, nullability, definitions, and
hashes must agree. Do not replace that architecture during a focused bug fix;
continue adding source/PE and repeated-construction invariants, then evaluate a
single substitution service or interned constructed-symbol factory as a
separate design slice.

PE and reflection loading require a dedicated boundary-consistency slice.
Every loader boundary must return the same compilation-owned semantic symbol
for the same CLI type whether it arrived from a reference facade, a runtime
implementation assembly, a forwarded signature, or a dependent library.
That audit must cover definitions and constructed forms, source/PE parity,
equality and hashing, generic parameter ownership, type forwarding, and
re-entrant member loading. Fix inconsistencies in the loader or symbol factory
that introduces them; extension lookup, overload resolution, workspaces, the
language server, and hosts such as the playground must not compensate for
split symbol identities.

The first contained invariant covers framework collection contracts. A
reflection signature resolving `IEnumerable<T>` through
`System.Private.CoreLib` and an implemented interface resolving it through the
`System.Runtime` facade now share the compilation's canonical collection
definition. This restores Raven Core extension lookup in mixed reference
universes. Canonicalizing every framework special type is intentionally left
to the dedicated slice because the remaining definitions have not yet been
audited for forwarded arity, ownership, construction, and identity behavior.

Nested inference now descends structurally through nullable, array, tuple, and
constructed named-type layers. Raven tuple symbols are source projections over
`System.ValueTuple`; substitution preserves that public projection, while
metadata identity treats the projection and its underlying runtime type as the
same ABI shape. Source and emitted-library tests require identical inference
for a type parameter nested in both `T?[]` and another constructed generic
argument inside a tuple. The available-state semantic path also refuses to
drop a generic candidate it cannot fully construct: it falls back to
authoritative binding instead of allowing a weaker non-generic overload to win
because of incomplete cached state.

This fix deliberately centralizes tuple reconstruction in `TypeSubstitution`,
but structural substitution is still duplicated by constructed named types,
constructed methods, overload inference, and semantic fast paths. Converging
those implementations onto one cycle-safe structural substitution service is
a prioritized symbol-model simplification. It must retain source/PE parity,
tuple element names, nullable wrappers, array rank and fixed length, ref/address
wrappers, nested containing-type re-anchoring, and type-parameter ownership.
The existing integration matrix is the safety boundary for that refactoring.
Structural substitution now uses child identity—not broad semantic equality—to
decide whether an immutable parent must be rebuilt. This matters for source
tuple projections: a tuple can remain ABI-equal to its original shape while
its projected element types have changed from method parameters to inferred
arguments. Tuple reconstruction also consumes the public field contract and
carries the substituted element type explicitly rather than requiring one
particular constructed-field wrapper used by only some symbol sources.

Repeated source construction now has an explicit ownership invariant. Two
independent constructions of the same containing generic type may be distinct
objects, but their open and constructed methods must compare and hash equally.
Each substituted method type parameter remains owned by its own open method
wrapper, while constraints that mention containing type parameters resolve to
the constructed containing arguments.

Incremental declaration isolation now covers generic members inside generic
source types as well as namespace functions. Editing one member body from valid
code to an unresolved name must leave a sibling's constructed containing type,
method type argument, and original declaration identity available in either
diagnostics-first or semantic-query-first order. The authored error remains
confined to the edited member body; it does not invalidate the constructed
sibling call.

Nested construction now has the corresponding source-to-PE invariant across
all three substitution layers. `Outer<int>.Inner<object>.Combine<string>` must
retain the constructed outer and inner containers, substitute the method
signature and its `V: U` constraint, and compare and hash equally after an
emit/reload boundary. PE name-indexed lookup normalizes a nested generic CLI
name such as `Inner`1` to the Raven-facing member name `Inner`; lazy lookup and
full member loading therefore expose the same symbol set.

This is an integration invariant, not only an internal symbol invariant. A
source-only test can pass while the same API fails as soon as it is packaged in
a library and consumed through metadata. Risky symbol-model coverage should
therefore use a source declaration, emit it, load it as a reference in a second
compilation, and repeat the public lookup and construction operations a normal
third-party consumer would perform.

Dependent method constraints now have that emitted-library coverage as well.
For a method constrained with `TDerived: TBase`, both fully explicit and fully
inferred valid calls select a constructed method, while the reversed type
arguments report the constraint failure. The diagnostics and semantic-query
paths agree: an invalid call has no selected symbol, reports
`OverloadResolutionFailure`, and retains the rejected method as a candidate.
Fast semantic queries must use the same constraint applicability check as full
overload resolution rather than publishing the only visible method solely
because lookup found one candidate.

Constraint filtering must also happen before conversion ranking without
creating a separate preference rule for generic methods. Given a constrained
generic overload and an `object` fallback, a value-type argument chooses the
generic identity conversion, while a reference-type argument that violates the
constraint chooses the fallback. This result is independent of declaration
order and whether diagnostics or symbol information is requested first. The
semantic fast path scores every remaining applicable candidate together; it
does not prefer a non-generic candidate before comparing conversions.

Input contracts are kept separate from those declared/read types. Ordinary
non-nullable parameters reject null and nullable arguments, `AllowNull`
permits such input without making reads nullable, and `DisallowNull` rejects it
even when the declaration type is nullable. Property assignment follows the
same rule using the setter value parameter, which is where C# emits these
attributes. PE properties now project their own metadata attributes as well;
accessor-parameter contracts remain owned by the corresponding method symbol.

Source and PE named types now share the Roslyn-like `MetadataName` contract: it
is the local CLI name, including generic arity but excluding namespace and
containing-type paths. `ToFullyQualifiedMetadataName` composes the complete
identity. Top-level code generation asks for that complete identity explicitly,
while nested types continue through `DefineNestedType`; public API consistency
therefore no longer depends on code generation interpreting a source-only name
shape.

One unsafe shortcut has been removed from that chain:
`ConstructedMethodSymbol.Equals(object)` and `GetHashCode()` no longer proxy to
the open definition. They use the same constructed signature identity as the
symbol comparer, preserving reflexivity and distinguishing different type
arguments without maintaining a second equality path.

Nullable parameter syntax is resolved in the declaration skeleton before
duplicate-signature checks. Reference nullability remains excluded from CLR
overload identity, but distinct underlying types remain distinct; a null
literal selects the more specific applicable reference parameter independently
of candidate or declaration order.

Available-state invocation lookup only publishes a result when it can select a
sound candidate. Ambiguous calls fall back to ordinary binding, and the bound
error retains its candidate set so `GetSymbolInfo` agrees with the ambiguity
diagnostic rather than reporting a generic overload-resolution failure.
Inapplicable overload sets likewise remain attached to the bound error for
language-service inspection.

Tests should cover inference, constraints, variance, extension methods, method
groups, lambdas, `null`, unions, user-defined conversions, and ambiguity. Each
test should assert the chosen symbol or diagnostic, not an internal lowering
shape.

### Lambda capture ownership needs one authoritative model

Target-typed lambda replay and Result propagation recently exposed a split
capture model: a lowered namespace function could retain an outer-parameter
access in a lambda body while the lambda's recorded capture set omitted that
parameter. Emission now contains this case by materializing the missing closure
field from the actual parameter access and copying the canonical outer argument.

Allocate a dedicated stabilization slice to inspect the relevant closure,
lambda-replay, canonical-method-symbol, and propagation-lowering changes from
the preceding 150 commits. Determine whether binder capture analysis should be
the single authoritative result consumed by the semantic model, lowering, and
emission, or whether the capture representation needs replacement. The end
state should remove reconciliation paths where possible and cover ordinary,
namespace, local, async, iterator, nested, and propagation-containing lambdas
with source/runtime behavior tests.

Ad-hoc-union target typing must be tested with an available `System.Union<...>`
carrier. Carrier coverage verifies alternative construction in assignment,
argument, and return contexts. If no compatible carrier exists, binding reports
a missing runtime capability; it must not infer a common nominal type or revive
an anonymous alternative-type mechanism.

Raven.Core's current `System.Union<...>` definitions are compatibility shims.
If .NET standardizes compatible platform union types, Raven should prefer the
platform definitions and stop treating its own declarations as the canonical
ABI. Selection must be based on a validated well-known-type contract—supported
arities, construction surface, metadata shape, and runtime semantics—not only
the metadata name.

The assembly transition needs explicit compatibility handling because equal
metadata names in Raven.Core and the platform assembly are not equal CLR type
identities. Raven.Core should omit its definitions for target frameworks that
provide the platform types and, where binary compatibility requires it, use
type forwarding to the platform definitions. Tests must cover Raven and C#
consumers, metadata round trips, mixed old/new referenced assemblies, and each
supported target framework.

### Pattern semantics are a high-risk convergence point

Pattern parsing, binding, flow narrowing, exhaustiveness, code fixes, and
lowering all need to agree. Current bound-pattern evaluation still has
unimplemented pattern kinds and recovery hacks for constant patterns.

The matrix must distinguish at least:

- sealed class hierarchies;
- sealed record hierarchies;
- parameterized unions;
- unions with declared cases;
- enums;
- nullable and union types;
- tuple, property, list, relational, logical, and discard patterns.

Empty and incomplete matches must receive diagnostics inside ordinary and macro
function bodies. Adding a new closed-hierarchy member must invalidate the
appropriate exhaustiveness results.

Workspace-edit coverage now exercises that invalidation contract for source
enums, declared union cases, and explicit sealed-hierarchy permit lists. Each
family is checked across the exhaustive, newly non-exhaustive, and restored
snapshots, with diagnostics and `GetMatchExhaustiveness` required to agree.

Nullable matching now composes the `null` case with the complete non-null
domain rather than replacing that domain with one opaque underlying-type case.
Focused coverage includes scalars, booleans, enums, sealed hierarchies, open
hierarchies with base-type or discard fallbacks, match statements, and the
missing-case code fix. A nullable sealed hierarchy therefore reports its
specific missing leaves followed by `null`, while an open hierarchy reports `_`
until a base-type or discard fallback is present. The same complete and missing
case sets are now required from source and emitted-metadata hierarchies in both
diagnostics-first and semantic-query-first order. Incremental edits that add a
permitted leaf invalidate the nullable match immediately, report only that new
leaf when `null` was already handled, and restore the original exhaustive state
without retaining stale diagnostics.
The same query-order matrix preserves the scrutinee's declared nullable symbol
while publishing non-null leaf types for each explicit typed arm binding, for
both source and PE hierarchy symbols.

Nested declared-union patterns now have a corresponding convergence invariant.
An outer payload case whose inner domain is covered by a logical `or` pattern
must be exhaustive both while the union declarations are in source and after
their assembly is emitted and reloaded, independent of diagnostic-query order.
This checks case ownership, nested payload projection, logical-pattern coverage,
and metadata reconstruction together instead of testing each layer in isolation.

Pattern binding also treats unsupported pattern node kinds as recoverable
semantic errors. Programmatically constructed or transient edited trees now
produce an invalid-term diagnostic and bound error pattern for unknown general,
comparison, unary, and binary forms rather than reaching a
`NotImplementedException`.

Literal binding follows the same totality rule. Unsupported token values and
programmatically constructed literal-expression kinds produce an invalid-term
diagnostic and bound error expression rather than a generic exception.
Interpolated-string binding also treats incomplete edited content as a normal
string-shaped recovery result and reports unknown constructed content rather
than throwing.

Pattern emission runs only after error diagnostics have prevented invalid bound
trees from reaching code generation. Its remaining totality checks therefore
name the unexpected bound pattern, designation, or operator kind as an internal
invariant violation; they are not user-facing claims that a valid Raven pattern
is unsupported.

The remaining root-binder function path is an ownership invariant, not an
unimplemented language feature. Function statements are bound by their
executable block binder; reaching the root now reports that invariant as an
internal invalid operation. Ordinary top-level, namespace-level, and nested
functions continue through block-owned declaration and body binding.

### Macro declarations need declaration parity

Recent work has improved local macro partitioning and isolation, but macro
declarations still travel through specialized compilation and source-masking
paths. They should follow the same principles as ordinary declarations:

- recognize the declaration and signature even when its body is broken;
- publish body diagnostics at the declaration;
- preserve unrelated macro declarations;
- resolve invocations to the declaration without replacing the body error with
  a misleading “macro not found” error;
- provide the same hover, outline, completion, navigation, and edit recovery.

Special treatment should remain only where compile-time execution genuinely
requires it.

### Source text remains allocation-heavy

`SourceText` now implements its public copy, line, and write APIs. Line
collections are snapshot-owned and cached, preserve line-break spans, and do
not recreate line objects on repeated queries. Writes use spans rather than
creating substring values.

Edits still rebuild whole strings, and positioned readers still slice strings.
This is primarily a quality and performance lane now that the reachable public
surface is complete.

The eventual representation should support cheap snapshots and spans without
creating strings in normal compiler paths. Caching should be snapshot-owned,
bounded, and invalidated by source identity rather than hidden global state.

### Diagnostic rendering repeats formatting work

`Diagnostic` is immutable, but each `GetMessage()` call currently projects
symbol arguments to display strings, allocates a new argument array, and runs
composite formatting again. Diagnostics are rendered repeatedly by sorting,
equality, command-line output, and language-server publication.

Investigate lazy formatted-message caching or argument normalization at
construction time. Any change must be backed by allocation measurements over
diagnostic-heavy compilations and tests proving identical messages, equality,
and hash codes for null, symbol, and ordinary value arguments. Measure retained
memory as well as throughput: caching every formatted message may trade short
lived allocations for excessive snapshot retention.

## Required test strategy

### Syntax equivalence

For every syntax family, start from valid and invalid examples and apply
insertions, deletions, and replacements at token boundaries. Compare a full
parse with the incrementally updated tree:

- root text;
- node, token, and trivia kinds;
- spans and full spans;
- missing and skipped tokens;
- diagnostic IDs, arguments, locations, and order.

Mutation tests should be seeded from current Raven samples, including macros,
unions, generics, attributes, patterns, interpolated strings, directives, and
file-scope declarations. They must assert equivalence, not merely that parsing
does not throw.

### Semantic equivalence

Build the same program both from scratch and through workspace edits. Query it
in multiple orders:

1. diagnostics before semantic information;
2. type information before diagnostics;
3. symbol information from declaration then use, and use then declaration;
4. concurrent queries from different documents;
5. edits that break and then restore a declaration.

Compare declared symbols, symbol and type information, conversions, constant
values, operations, data-flow results, and diagnostics.

Coverage is risk-based rather than combinatorial. Every fix should select
representative paths that exercise distinct compiler ownership or projection
mechanisms, then add boundary cases where a failure would contaminate later
binding, flow, emission, metadata, or editor results. High-value seams include
source versus metadata symbols, open versus constructed generics, declaration
versus use sites, contextual versus uncontextual binding, full versus
incremental snapshots, valid-to-invalid-to-valid edits, and ordinary versus
macro declarations.

Public operations must describe source semantics rather than lowering
artifacts. Pattern-based `for` loops therefore expose their source pattern and
do not publish the synthetic iteration temporary as a user local. Ordinary and
pattern-based `while`, `for`, `loop`, and `match` forms have focused operation
coverage so analyzers see the same accepted control-flow families as binding.

### Error isolation

Each declaration family needs tests where its signature is valid and its body
is broken. Later declarations and uses must continue to bind. Repeat this for
top-level functions, methods, accessors, constructors, local functions, macro
functions, types, extensions, and union cases.

Namespace-level generic functions now have focused isolation coverage. A body
error does not prevent a valid sibling from being explicitly constructed, and
an invalid constraint clause naming a missing type parameter does not poison
sibling lookup. Both diagnostics-first and symbol-first queries keep the
selected constructed sibling and confine errors to the broken declaration.

Accessor and constructor bodies have the same incremental invariant. Editing
either body to contain an unresolved name preserves its declared signature and
a sibling method's declaration and call-site resolution, regardless of whether
diagnostics or semantic queries force binding first. Diagnostics remain within
the edited declaration instead of contaminating the containing type.

Macro declarations now carry that invariant through a workspace edit as well. An
invalid match introduced into one macro body publishes its authored diagnostic,
the macro invocation still resolves to the recognized declaration, and a valid
sibling macro continues to expand. This is covered in both diagnostics-first
and semantic-query-first request order so editor feedback cannot depend on
which language-service request happened first.

The isolation boundary also holds across documents. Editing a generic function
body to an unresolved name in one file preserves that declaration's generic
signature and leaves a constructed call to a valid generic function in another
file fully resolved. Diagnostics remain attached to the edited tree in both
diagnostics-first and semantic-query-first order.
The same isolation now covers overload siblings in one document: introducing a
body error into a generic overload preserves a valid non-generic overload and
its selected call symbol, while diagnostics remain confined to the edited
declaration.

### Behavioral conformance

Prefer observable language behavior and public compiler APIs over assertions
about internal bound nodes, lowering steps, or emitted instruction sequences.
Where the specification and implementation disagree, reduce the case and make
an explicit language decision before locking the test.

## Current risk register

The highest remaining risks after the current stabilization batch are:

1. **Open-to-constructed generic symbols (high)** — wrapper ownership and
   substitution are still distributed across named types, methods, parameters,
   constraints, and metadata projection. Nested source/PE construction now has
   a three-layer invariant and a shared local `MetadataName` contract.
   Constructed methods also preserve their own type-parameter ownership while
   substituting a containing type argument inside nested generic constraints
   such as `IEnumerable<T>`. Equivalent source and emitted-metadata constructed
   types now have equality and hash coverage across constructors, parameters,
   properties, accessors, and generic methods. Continue boundary invariants
   before considering a central construction redesign.

Constructed properties, indexers, and events now form a self-consistent member
graph on both sides of emit. Their accessor methods associate with the
substituted property or event rather than the open definition, accessor and
ordinary method parameters are owned by the substituted method, and repeated
accessor queries return the same immutable projection. Generic property,
indexer, event, accessor, constructor, and ordinary-method types compare and
hash equally after Raven source is emitted and consumed through PE symbols.

Nested generic construction follows a definition/view split: an inner type
parameter remains owned by its generic definition, while a lookup through a
constructed outer type reanchors the inner view and substitutes outer and inner
arguments into its members independently. Tests assert both halves so future
construction work does not confuse definition identity with projected member
ownership.
Constraint views now follow the same rule. An inner parameter declared as
`TInner : IBox<TOuter>` remains owned by the inner definition, but a lookup
through `Outer<string>.Inner<TInner>` publishes `IBox<string>`. Constructor
binding validates the final constructed type as a backstop for member-access
paths that defer generic construction; consequently an invalid nested
construction is rejected consistently from source and emitted metadata.
Independent reconstruction of the same outer, nested, and method layers now
also has an equality/hash invariant, including the final method's containing
type. This catches substitution views that look correct but lose stable symbol
identity when rebuilt through a separate lookup path.

Source and emitted-library invocation now also agree on successful nested
construction and on rejecting a method constraint such as
`TValue: IEnumerable<TInner>`, including diagnostics-first and symbol-first
queries. Rejected candidates retain both constructed containing-type layers in
source and metadata. The source fix belongs to lazy declaration reconstruction:
refreshing an inner type's member signatures must reanchor the refreshed type
to its already-constructed outer receiver instead of manufacturing a shallow
`Inner<TInner>` view. Public constructor type information likewise reports that
constructed receiver rather than the constructor's `unit` return type.
Inferred calls rejected by a generic constraint now retain the constructed
candidate for public semantic queries, including its inferred arguments,
return type, and projected nullable parameter. Source `T?` and metadata
`System.Nullable<T>` normalize to the same Raven nullable shape during
inference and candidate construction.
Inference through a nullable constructed value parameter such as `Box<T>?`
also agrees across source and emitted metadata, retaining Raven's nullable
wrapper around the constructed `Box<string>` view in either query order.

The constructed named-type wrapper still exposes a category inconsistency:
every constructed named type implements both `UnionSymbol` and
`UnionCaseTypeSymbol`, even when its definition is an ordinary class. Internal
helpers compensate by checking `IsUnion` and `IsUnionCase`, but a compiler API
consumer can reasonably interpret the interfaces themselves as category
markers. A focused subtype-splitting experiment could not yet isolate that
change because the current Raven Core source fixture already fails around
generic `Optional`/`Result` case projection. Restore and lock that integration
baseline before changing the wrapper categories. The eventual fix must then
route all named-type construction and nested reanchoring through a
category-preserving factory, cover ordinary types and generic unions from both
source and PE symbols, and only then remove the union interfaces from the
ordinary constructed wrapper. Until that migration is complete, compiler code
must use `TryGetUnion()` and `TryGetUnionCase()` rather than raw interface
tests.
2. **Flow fixed points (high)** — branch, loop transfer, and ordinary
   try/catch/finally joins are covered, but the binder-owned non-null set is not
   yet a general control-flow fixed-point engine. Labeled loop transfers now
   share the ordinary loop-owned state, and abrupt `try`/`catch` branches are
   excluded from normal joins. A completing `finally` is applied after the
   exceptional join and can establish a definite non-null fact independent of
   diagnostics query order. Nested labeled `continue` transfers now contribute
   to the target outer loop's back edge, and a filtered catch plus its fallback
   catch join to the repaired post-state in either query order. A `continue`
   inside a `try` also contributes its mutation to the enclosing loop's back
   edge despite a sibling catch exit, in either query order. A completing
   `finally` is applied before that transfer reaches the back edge, so its
   mutations affect the next iteration as required. Conversely, an abrupt
   `finally` replaces the pending transfer and prevents mutations in the
   abandoned path from weakening a nonexistent next iteration. The public
   reachability analysis independently recognizes that replacement and marks
   code following the resulting non-completing loop unreachable. A nested
   labeled `continue` passing through `finally` now has an explicit outer-loop
   invariant as well: mutations in the finalizer reach the target loop's back
   edge in either semantic-query order. Continue with mixed loop/exception
   cycles rather than rechecking the covered single-cycle forms.

Abrupt expressions must remain abrupt through every eagerly evaluated wrapper,
not only when they are the direct initializer or statement expression. Public
reachability now follows nested `return`/`throw` expressions through invocation
arguments, unary operations, receivers, indexing, assignments, and object
construction, and reports nested return nodes in `ControlFlowAnalysis`. Lazy
operators and conditional access retain their branch-sensitive rules; an abrupt
operand makes the whole expression abrupt only when that operand must execute.
3. **Generic overload conformance (high)** — explicit and inferred constraints,
   higher-order method groups, metadata methods, candidates, and edit recovery
   have representative coverage. Equivalent constructed signatures now apply
   the standard non-generic-over-generic tie-breaker independent of declaration
   order for both direct invocation and method-group conversion. The latter is
   covered in diagnostics-first and symbol-first query orders; conversion
   ranking and less common inference forms still need a matrix. Numeric ranking
   now also has a three-candidate transitivity invariant: an `int` argument
   selects `long` over both `float` and `double`, independent of declaration and
   semantic-query order. Generic inference independently extracts multiple type
   arguments from a constructed metadata parameter such as
   `Dictionary<TKey, TValue>`, also in both query orders. Dependent constraints
   loaded from emitted metadata are likewise checked consistently whether
   diagnostics or the selected constructed method is requested first.
   Raven's partially explicit generic calls also infer leading type parameters
   through nested constructed arguments while right-aligning the explicit
   arguments, in either query order.
   Higher-order inference now has a source/PE parity invariant as well: a
   generic static method group passed to a generic `Func<TInput, TResult>`
   consumer constructs both methods with the same inferred input and result
   types before and after the provider assembly is emitted, independent of
   whether diagnostics or symbol information is requested first.
   Generic by-reference calls now infer from the referenced storage element
   rather than constructing illegal address-shaped type arguments. Source and
   metadata `ref T`, `out T`, and `in T` methods agree in both query orders,
   while ordinary applicability retains exact by-reference-kind validation.
   Lifted numeric conversions use that same ranking under Raven's nullable
   wrapper: `int?` selects `long?` over `double?`, independent of declaration
   and query order. Nullable wrapping does not introduce a second ranking
   policy.
   User-defined conversion classification now compares every applicable
   candidate on its standard source and target legs. Exact source and exact
   target operators win independently of declaration and semantic-query order;
   candidates that improve conflicting legs remain ambiguous instead of being
   selected by member enumeration order. Exact implicit conversions retain a
   bounded fast path so deterministic selection does not turn global extension
   conversion discovery into a build-time penalty.
4. **Unified nullability contracts (high)** — declared annotations are the
   semantic truth for both reference and value types. Imported `MaybeNull`
   returns project to a static nullable result, while `AllowNull` and
   `DisallowNull` affect input contracts. Conditional .NET flow attributes do
   not refine Raven storage. Generic type and method
   parameters now preserve `class`, `struct`, `new()`, `notnull`, base-class,
   and interface constraints across Raven source and emitted metadata. PE
   loading recognizes Raven's standard `NullableAttribute(1)` encoding for an
   otherwise unconstrained `notnull` parameter instead of dropping that
   semantic constraint. Dependent and nested constraint shapes still need
   equivalent construction coverage. Source and PE projections must yield the
   same static type without query-order-dependent nullability state.

Raven-emitted nullable generic contracts now have an explicit round-trip
invariant. For a reference-constrained `T`, nullable parameter and return uses
are observed as nullable by .NET reflection, reload as nullable type-parameter
uses through PE symbols, and remain nullable after constructing the containing
type with `string`. This covers annotation emission, metadata loading, generic
ownership, and substitution at the interop seam without expanding flow rules.

Generic variance has the same source/ABI parity requirement. Raven now emits
the CLR covariance and contravariance flags for `out` and `in` interface type
parameters, and tests apply the corresponding interface conversions before and
after the Raven assembly is reloaded through PE symbols. A variance rule is not
stable if it works only while the declaration remains in source.

Explicit postfix null suppression has its own semantic identity. It removes the
nullable annotation from the expression's public `TypeInfo` and from an
inferred local without pretending that branch analysis established a reusable
flow fact. This distinction prevents `value!` from changing the declared symbol
or leaking a narrowing fact to later reads of `value`.

Conditional access performs an expression-local receiver conversion from `T?`
to `T`, so extension receiver applicability sees `T` only inside the `?.` path
while the overall expression remains nullable. The original receiver storage
is not refined.
5. **Incremental declaration isolation (high)** — ordinary and generic namespace
   functions have body/signature query-order coverage. Accessors, constructors,
   generic members, overloads, and field initializers now preserve sibling
   resolution after body or initializer edits. Event and property accessor edits
   also reconstruct the accessor method/body binder through the incremental
   semantic path, retaining parameters and fresh local symbols without forcing
   complete declaration binding. Typed conditional bindings recover
   equivalently under incremental and full parsing and publish fresh semantic
   identities after a rename. Macro partitions and less common declaration
   families remain less complete. Broken signatures and bodies must never
   contaminate unrelated declarations or replace local errors with
   invocation-site resolution failures.

Nullable match editing now has a focused recovery invariant. Removing an arm
expression must produce the same syntax and diagnostics under incremental and
full parsing, retain the surrounding match node, and leave unrelated sibling
declarations resolvable. Restoring the expression must remove the transient
errors and recover the original exhaustiveness result in either semantic-query
order. This keeps an ordinary incomplete editor snapshot local instead of
turning it into stale semantic state or document-wide declaration loss.

These priorities describe correctness risk, not a request for a broad rewrite.
Each slice should keep using the smallest failing semantic boundary and a
public diagnostic, symbol, type, operation, metadata, or runtime assertion.

### Refactoring signals from recent stabilization

The recent commit history is concentrated in `BlockBinder`, semantic-model
queries, overload resolution, control-flow analysis, and constructed symbols.
That concentration suggests the following bounded refactoring direction:

- keep contextual target typing scoped to the expression root that owns the
  target; descendant expressions receive a target only through an explicit
  language rule;
- prefer control-flow analysis over already-bound roots, so public analysis
  cannot re-enter the binder merely to rediscover a condition or filter;
- centralize construction, substitution, and nested reanchoring before
  splitting symbol wrappers into more precise public categories;
- share parser recovery boundaries between declaration families, while
  retaining family-specific parsing where their grammars genuinely differ;
- keep declared nullability, nullable metadata contracts, and optional null
  flow facts as separate layers with explicit hand-off points.

These are maintenance boundaries, not large rewrites. Each extraction should
follow a failing or ambiguity-revealing test and preserve source/PE and
diagnostics-first/symbol-first parity. The root-scoped target-type frames and
shared parameter-list recovery boundary are completed examples of this style.

### Latest focused verification gates

The latest stabilization batch added or re-established these boundaries:

- required conditions, loop expressions, lock receivers, and match scrutinees
  propagate nested abrupt completion into public control-flow analysis;
- catch filters preserve abrupt completion through binary, member-access, and
  unary wrappers without re-entering semantic binding;
- constructed generic conversion operators retain substituted parameter,
  return, and containing-type symbols in source and emitted metadata, in either
  semantic-query order;
- nested constructed self types and generic extension-method inference agree
  between source and emitted metadata;
- target typing is scoped to the owning expression root, preventing a return or
  other nested expression from inheriting the surrounding Boolean target;
- incomplete namespace-function and method parameter lists recover at a body,
  expression body, or constraint boundary while retaining later declarations;
- alias directives over ad-hoc unions resolve to the constructed
  `System.Union<...>` representation supplied by Raven Core rather than the
  removed legacy type-union mechanism;
- macro body edits publish authored diagnostics while retaining sibling macro
  declarations, invocation resolution, and method-like hover behavior;
- `MaybeNullWhen` source, Raven-emitted PE, and external-metadata behavior,
  incremental parser recovery, overload resolution, and assignment/reachability
  analysis all have focused passing suites. These gates should remain targeted
  during ordinary stabilization; a full baseline is reserved for broad or
  release-boundary validation.

## Proposed order of work

1. **Incremental syntax correctness** — preserve or recompute diagnostics and
   add full-versus-incremental equivalence tests.
2. **Parser totality** — remove source-reachable throws and expand recovery
   mutation tests using current syntax.
3. **Semantic cache identity** — test query permutations and replace manual
   target-sensitive cache classification with a general model.
4. **Declaration isolation** — make broken ordinary and macro bodies retain
   valid signatures and localize diagnostics.
5. **Flow semantics** — settle definite assignment, nullability, returns,
   reachability, and public flow APIs.
6. **Conversions and overloads** — create a conformance matrix and resolve
   generic method-group and ambiguity gaps.
7. **Patterns and exhaustiveness** — align parsing, binding, flow, diagnostics,
   code fixes, and lowering for every closed family.
8. **Symbol API audit** — eliminate reachable incomplete contracts and
   centralize duplicated constraint logic.
9. **Source and cache performance** — adopt non-copying text snapshots and
   measure compiler and language-server edit workloads.

The first seven items define the dependable behavioral reference needed by a
port. The later items can overlap with port preparation when their observable
contracts are already established.

## Exit criteria for beginning the compiler port

Error-type construction is now an absorbing recovery operation: calling the
public named-type `Construct(...)` API on an `ErrorTypeSymbol` preserves that
symbol for any supplied arguments rather than throwing. Tooling can therefore
continue generic-shaped semantic inspection while declarations are incomplete.

The port can begin incrementally when:

- the compiler-writing subset has an explicit supported-feature inventory;
- the porting ledger distinguishes contractual behavior, known defects,
  structural debt, and cleanup that is intentionally deferred;
- the C# bootstrap compiler builds representative Raven-written
  compiler-shaped workloads deterministically;
- no source edit in that subset reaches a generic exception or an unimplemented
  semantic contract;
- full and incremental syntax and semantic equivalence suites pass;
- semantic results are independent of query order and concurrency;
- error recovery preserves unrelated declarations;
- flow, conversions, overloads, generics, and patterns have conformance
  coverage sufficient for compiler code;
- direct workspace construction and MSBuild loading agree on equivalent project
  inputs, while the workspace remains usable without MSBuild;
- remaining gaps are documented as intentionally out of the compiler-writing
  subset or safe to address during the port.

At that point, Raven-authored compiler components can be introduced one
boundary at a time and checked against the same suites. Each component carries
its focused tests and can replace the C# implementation independently when the
architecture permits it. The existing compiler continues to receive
correctness, diagnostics, recovery, and performance improvements throughout
that process. Selected public API contracts may already be Raven-native under
the pre-bootstrap adoption plan; after parity is established, the Raven
implementation enters a separate internal Raven-native cleanup phase.

## Static projection calls discovered during porting (2026-11-12)

Porting bound-expression symbol information exposed two defects in imported calls.
`ImmutableArray.CreateRange` is an ordinary static method, but Raven classified
it as an extension because its container carries `ExtensionAttribute`. Metadata
import now requires the attribute on the method itself; a container marker does
not turn all static helpers into extensions. Existing extension-block marker
handling remains separate.

Candidate filtering also subtracted the first parameter for all extension methods,
even when callers supplied that argument explicitly in static form. Together the
bugs discarded the applicable two-parameter projection overload and kept an
inapplicable overload whose callback takes two inputs. Lambda parameter inference
failed despite correctly inferring the array element type.

Filtering now omits parameter zero only for an actual implicit extension receiver.
Instance and pipe callers supply that receiver to the filter; type-qualified and
ordinary static calls count every argument. Regressions exercise ordinary
`ImmutableArray.CreateRange`, its metadata classification, and real
`Enumerable.Select` extension calls in both static and instance form, with ordinary
and static lambdas. No language syntax, generic inference rule or public API is
changed.

The shared binder and PE importer own these fixes; there is no separate native
inference policy to duplicate. Neither component is ported yet. The C# bootstrap
fixes enable the direct Raven helper translation without extra type annotations.
Validation logs are under `artifacts/compiler-port/immutable-array-inference/`.
Modern .NET metadata tests do not establish native neoCLR execution.

Validation: the 73-case inference/delegate baseline passed; both reduced ordinary
and static lambda cases failed before the fix. Afterward 162 focused/adjacent
inference and extension-method cases passed, followed by all 10 final regressions
including explicit extension overloads in static, instance and pipe forms. The
unchanged Raven helper compiled and passed its 12 shared symbol-information tests
with the final compiler. Temporary binder tracing was removed.

### Bound rewriter iterator inputs — 2026-11-12

Review for the Raven rewriter port exposed a bootstrap defect in
`BoundTreeRewriter.VisitSymbolList`: unknown-length enumerables leave spare
builder capacity, so unconditional `MoveToImmutable()` throws. Retain the
zero-copy move when count equals capacity, otherwise use `ToImmutable()`.
Enumeration remains single-pass; symbol visitor order and intentionally null
slots are preserved. This is shared compiler infrastructure, not target policy.
The rewriter is not yet translated; its Raven port must retain this correction
and run the same C# symbol-list contract tests.

Validation: 14 adjacent visitor tests passed before the change; four of five new
cases reproduced the original exception. After the fix, all 19 focused/adjacent
cases pass on .NET 11 and the targeted compiler build succeeds. Evidence:
`artifacts/compiler-port/rewriter/`. No native target execution is claimed.

### Generic iterator state ownership — 2026-11-12

The bound-tree rewriter port exposed a compiler emission crash for a generic
iterator such as `Values<T>(value: T) -> IEnumerable<T>`. Its synthesized state
previously had no method-derived type parameters and retained the source method's
`T` in interface/field signatures. Emission resolved it to a signature placeholder,
then attempted unsupported reflection over the constructed interface.

Iterator states now declare their own type parameters, preserve and substitute
constraints, and substitute element/parameter/hoisted-local field types. The
original method constructs the state and accesses its fields using its own type
arguments. During state-body emission, scoped aliases map references from the
original lowered body to the state parameters. Nongeneric iterators avoid an
alias-scope allocation. This preserves lazy execution and fixes the underlying
ownership error rather than catching the reflection failure or materializing
iterator results eagerly.

The C# emitter/lowerer and synthesized symbol are not yet ported; the corrected
bootstrap compiles the direct Raven rewriter. The native async POC uses its own
callable-plan/runtime-helper lowering, not this CLI state representation. Its
semantics remain subject to native validation; no native execution is claimed.

Validation: the reduced generic iterator initially failed for value and reference
elements while seven existing iterator capture tests passed. Final validation
passes 45 focused/adjacent cases, including eight generic enumerable/enumerator,
foreach, containing-type, constraint and async cases. The corrected bootstrap
emits the Raven rewriter and all 11 shared rewriter tests pass against it.
Compiler build and whitespace checks pass. Evidence: `artifacts/compiler-port/rewriter/`.

### Type-test header and value-body boundary — 2026-11-12

Porting implicit-return rewriting exposed a parser ambiguity in a conditional
ending with `is SomeType` followed by `{ result }`. Property-pattern recovery
accepted a bare identifier/member path without its required colon, consuming the
body brace and reporting a missing colon/semicolon. C# and Raven parsers now
require the colon when recognizing a nonempty typed property clause in a
control-flow header. Explicit property patterns remain valid, empty bodies remain
bodies, and recovery outside headers is unchanged. This is shared parser behavior.
The language reference is also the website source; syntax tokens and TextMate
highlighting rules are unchanged.

Validation: five new end-to-end cases reproduced the original parser errors;
33 adjacent/valid cases passed. After correction, 89 C# syntax cases and 51
shared pattern-parser cases against the emitted Raven parser pass on .NET 11.
The compiler build and whitespace checks pass. Evidence:
`artifacts/compiler-port/header-pattern/` and `artifacts/compiler-port/implicit-return/parser-*.log`.

### Implicit-return block scope preservation — 2026-11-12

Direct translation of `ImplicitReturnRewriter` exposed two block-reconstruction
paths that retained disposal locals but reset `IntroduceILScope` to its default.
Both the C# and Raven helpers now pass the original flag when replacing a trailing
expression or conditional. The candidate query's intentionally absent output is
nullable with `NotNullWhen(true)` in both languages. Eligibility and branch
rewriting policy are unchanged; this is scope metadata preservation, not a new
implicit-return language rule.

Validation: the original scope bug failed two focused cases. After correction,
68 C# focused/adjacent cases and all 13 shared cases against the emitted Raven
helper pass on .NET 11. Compiler builds pass for .NET 10 and .NET 11. Evidence:
`artifacts/compiler-port/implicit-return/`. Native neoCLR execution was not tested.

### Qualified nameof value receivers — 2026-11-12

Porting `BoundConstantPattern` exposed that `nameof(expression.Type)` failed
because qualified operands were interpreted as namespace/type paths. The binder
now resolves their member-access expression form in lexical scope first. This
retains compile-time-only evaluation and fixes locals, parameters and nested
value-member chains without changing namespace/type fallback behavior.

The reduced constructor case also exposed missing initializer-binder ownership
for semantic queries. The binder factory now creates a constructor-initializer
binder for that syntax, and full initializer binding caches its owning binder.
Queries before and after diagnostics must resolve the same parameter members.
These are shared compiler paths used by both targets; the binder has not yet
been ported to Raven. The Raven constant-pattern source keeps the original
`nameof(expression.Type)` expression and consumes the corrected bootstrap.

Validation: the three original local/parameter receiver cases failed before the
fix while the three existing nameof cases passed. The final suite passes 38
nameof and adjacent constructor cases, including cold and warm semantic queries
and a nested member chain. The .NET 11 compiler build passes. Evidence:
`artifacts/compiler-port/pattern-optimizer/nameof-*.log`. Native neoCLR execution
was not tested; the correction is in shared binding, not a CLI bridge encoding.

### Partial base headers before override validation — 2026-11-13

The pattern-optimizer port exposed false RAV0307 diagnostics when the generated
partial rewriter file was bound before the handwritten part supplying its base
class. Override validation temporarily saw `object`, cleared the method's virtual
flags, and contaminated later derived overrides even though the final symbols
had the correct hierarchy. Ordinary query-first tests hid this ordering defect.

Nominal type binding now completes another partial part's header, in its owning
binder/import scope, when the type's base is still the default `object`. Completed
base headers are not revisited. Binder-owned diagnostics/state are retained. This fixes declaration ordering rather than skipping nonvirtual
candidates or suppressing override diagnostics. The shared binder is not yet
ported, so Raven sources consume the corrected C# bootstrap; both output targets
use this binding path. No native runtime execution is claimed.

Adjacent runtime coverage exposed a separate pre-existing primary-constructor
identity defect: repeated registration created a fresh constructor that the type's
member deduplication ignored. Later initializer binding populated that discarded
symbol instead of the emitted constructor, producing zero instead of the supplied
base argument. A comparison build of the committed compiler reproduced the
failure. Registration now reuses the constructor belonging to the same primary
declaration. Runtime tests exercise both source orders and partial parts with and
without a repeated base list.

Validation: eight reduced override cases failed before correction. The committed
compiler comparison also reproduced the primary-constructor runtime failure.
After both corrections, 234 partial/override/namespace/pattern cases and 91
primary-constructor, record and imported-union cases pass on .NET 11. Compiler
builds pass for .NET 10 and .NET 11. Evidence:
`artifacts/compiler-port/pattern-optimizer/` (`partial-base-forced-before.log`,
`constructor-reference-tests.log`, `validated-adjacent.log`,
`constructor-record-adjacent.log`, and build logs).


### Type-qualified instance members in nameof

Attribute-usage porting exposed rejection of `nameof(AttributeUsageAttribute.AllowMultiple)`.
The operand was resolved only as an ordinary expression, which incorrectly required
an instance. The nameof-only symbol lookup now resolves accessible instance members
through the bound type receiver, including inherited and generic members. Runtime
member access is unchanged. This fix lives in the shared binder (not yet ported to
Raven) and therefore applies to both target configurations; validation executes on
modern .NET, not the native neoCLR runtime. Four reduced regressions failed before
the correction. The final nameof suite passes 18 tests; the pre-change adjacent
enum/span/nameof baseline passes 237 tests, and net10.0/net11.0 core builds pass.
This changes semantic lookup only; syntax and TextMate tokenization are unchanged.
Evidence: `artifacts/compiler-port/attribute-usage/nameof-*.log`.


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

Evidence: `artifacts/compiler-port/attribute-usage/span-*.log`; four of five new
regression cases failed before the correction.


### Fluent chains at match-arm boundaries

Porting source attribute routing exposed leading-dot call chains being split into
new match arms. Both parsers now speculatively parse a possible dot-pattern header
and preserve the boundary only when followed by `=>` or `when`. Checkpoint rewind
restores consumed tokens, trivia and diagnostics, and newline mode is restored
explicitly. The C# parser suite passes 82 cases (76 baseline plus six shared new
cases); the original fluent-chain regressions failed before the fix. This changes
no token shapes, so TextMate highlighting needs no update. Evidence:
`artifacts/compiler-port/match-arm-continuation/` and
`artifacts/compiler-port/attribute-routing/parser-*.log`.

The six new parser contracts also pass against the emitted Raven parser, and
the production routing source emits with the multiline chains restored.


### Abstract partial symbol generation

Splitting SourceSymbol's compilation compatibility helpers exposed generation of
`VisitSourceSymbol` calls even though the abstract base has no corresponding
concrete visitor case. The symbol model loader now collects abstract/closed
identity across all partial declarations before selecting concrete symbol models.
The regression includes a base-bearing partial separate from its abstract partial
and checks both C# and Raven output for the remaining concrete type. The initial
regression failed with an extra model; core builds failed on missing visitor
methods before the fix. Evidence: `artifacts/compiler-port/source-symbol/`.

The abstract-partial generator regression and eight adjacent generator tests pass.
`SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completes successfully after regeneration.
No RavenDoc site generation was run.


### Source member lifecycle during porting

The field/property/event slice exposed eight failing C# contract cases: source
events bypassed VisitEvent, debugger attributes classified enum values as primitives,
and derived attribute caches survived declaration or required/association changes
and deferred source-core completion. Both maintained sources now use virtual cache
invalidation and defer augmented caches until source declarations are available.
Ten shared tests also cover accessor/storage/mutability and event associations; all
ten pass against the emitted Raven translations. Evidence is retained under
`artifacts/compiler-port/source-members/`. These are compiler API corrections,
not changes to syntax, highlighting or language-service presentation.


### Source module referenced lookup

Container porting exposed repeated lookup of the first matching referenced type:
Any enumerated the lazy query and FirstOrDefault repeated it. A shared provider
call-count regression fails with two lookups before the fix; C# and Raven now
perform one FirstOrDefault predicate traversal. Source declarations still take
precedence. The PE-only lookup selection remains in the compilation-owned adapter.


### Generated block expressions in arrow bodies

Porting a lazy substituted-parameter getter exposed a missing return conversion
diagnostic for `=> cache ??= value`. Raven intentionally gives assignments unit
semantics. Method-body binding previously flattened every BoundBlockExpression,
including compiler-generated assignment scaffolding, before checking the declared
return type. It now flattens only explicit source BlockSyntax bodies; generated
block expressions retain normal return conversion checking. The unported shared
binder owns the correction, including neoCLR configurations. The Raven getter and
its C# counterpart use separate assignment/return statements. No syntax, highlighting
or completion rule changes; the existing language rule is now diagnosed correctly.
Evidence: `artifacts/compiler-port/constructed-types/coalescing-return-before.log`
and `return-final.log`; the original emitted getter reached the defensive runtime
throw, while explicit returns already produced RAV1503.


### Substituted parameter interface caches and reference classification

Direct shared tests reproduced an InvalidOperationException from MoveToImmutable
for a two-interface closure and a false IsReferenceType result after a class
constraint substitution. Both source implementations now copy variable-sized
builders with ToImmutable and classify the substituted constraints. The tests
cover empty/direct/inherited interface sets, deduplication, repeated cached
queries, substituted base type and preserved original-definition identity.
These corrections apply before target-specific metadata or code generation.

### Formatter boundaries found during constructed-type porting

Formatting the large constructed-type translation exposed repeated ancestor
scans in SyntaxNormalizer.IsImplicitLineBreakToken. A managed stack sample
showed GetLastToken enumerating ancestor descendants for interior tokens. Both
implementations now stop at the first node containing a later token. A guarded
format of the approximately 1,200-line type completes in about 0.4 seconds on
the development machine; the original attempt was stopped after roughly two
minutes. This is observational evidence, not a timing assertion in the tests.

The same attempt exposed invalid newlines in recursive property patterns and
interpolated strings, and token merging for `out _`. Both normalizers distinguish
pattern braces from block braces, preserve interpolation trivia, and retain the
space after out. Regressions check reparsing, token identity, member boundaries,
large-type stability and existing property-pattern display spacing. No language
rule or target policy changed.

### Explicit interface property identity during source-type porting

SourceNamedTypeSymbol has internal properties and explicit SourceNamedTypeIdentity
projections with the same simple names. The faithful Raven translation exposed
false RAV0111 diagnostics: duplicate checking compared only the simple name and
property shape. The property binder now also compares the qualified metadata
name. Three reduced cases failed before the fix (ordinary/explicit declarations
in either order, and two distinct interfaces). Repeated ordinary or explicit
identities remain diagnosed. All 57 focused explicit-interface, abstract-member,
partial-property and property-declaration cases pass afterward. Evidence:
`artifacts/compiler-port/explicit-property-identity/`. The binder has not yet
been ported; retain this fix when translating it. No runtime encoding or grammar
change is involved, and no native execution is claimed.

## Missing tuple-type separators during the source-method port

Malformed tuple types such as `(int First, int Second)` and
`(first: int second: string)` could omit separator slots without a parser
diagnostic, leaving a broken separated list and crashing type binding. Both
maintained parsers now report a missing comma and retain a missing separator
token. Named tuple types still use `name: Type`; C#-style trailing names are not
accepted as Raven tuple syntax. This is shared recovery behavior, independent of
target runtime encoding, and does not change valid language syntax.

Three shared direct-parser cases fail before the fix in C# and emitted Raven.
Additional semantic regressions exercise full compilation diagnostics rather than
allowing the parser error to hide a later crash. Evidence is retained under
`artifacts/compiler-port/tuple-type-recovery/` and
`artifacts/compiler-port/source-method-group/tuple-*.log`.

## Explicit interface forwarding during generic state-machine parity

A generic state-machine parity test exposed a stack overflow in the Raven
SourceNamedTypeSymbol identity adapter. The source was correct: its explicit
HasMutableMemberShape getter forwards to the ordinary virtual property. Class
lookup incorrectly included the explicit implementation and selected it first
when declared first. The defect affected both lexical lookup and a separate
implicit-instance fast path. Both now share the existing explicit-implementation
filter used by qualified lookup. The binder is not ported yet, so this correction
is maintained in C# and must accompany its eventual translation.

The reduced semantic test fails before the fix when the explicit declaration is
first. A guarded runtime repro returns -1 instead of 7 without overflowing the
test host; neoCLR-selected semantic validation reproduces the same wrong symbol.
Evidence: `artifacts/compiler-port/explicit-property-forwarding/` and the original
generic parity crash in `artifacts/compiler-port/source-method-group/generic-raven.log`.

## Virtual-member fidelity discovered by the source union port

The Raven SourceNamedTypeSymbol translation used `open` for three virtual C#
properties. Raven's overridable-member modifier is `virtual`; using `open` did
not make their getters virtual. Derived union declarations exposed this through
RAV0307, and shared reflection tests now verify all three virtual metadata slots.
The corrected translation preserves C# semantics without changing the language.
Acceptance of ineffective `open` on a member still needs a focused modifier
validation diagnostic; do not treat that accepted spelling as supported semantics.
Evidence: `artifacts/compiler-port/source-unions/emit.log`, `emit-fixed.log` and
`raven.log`.

## Reject ineffective open member modifiers

The source-union port exposed that `open` on a property was silently ignored.
Shared TypeMemberBinder validation now reports the existing RAV0332 diagnostic
at `open` on methods, properties, indexers and events. The extension-indexer path
already validates all its modifiers, so it retains that existing diagnostic path
without duplicate reporting. `open` classes and `virtual`/`override` members keep
their distinct existing semantics. Both .NET and neoCLR-selected semantic tests
exercise the rejection; no native execution is implied. The binding layer has
not been ported yet, so this correction belongs to the C# bootstrap compiler and
must be retained when that layer is translated.

This is diagnostic validation rather than a new syntax form. The inheritance
reference is updated; existing grammar highlighting remains suitable. Editor
clients receive the compiler diagnostic through their normal semantic API path.
The initial regression also observed an expression-bodied derived indexer getter
with IsVirtual true but IsOverride false in the member collection. That symbol
contract remains a separate investigation; the invalid-modifier test does not
claim to resolve it. The original assertion failure is preserved in
`artifacts/compiler-port/open-member-modifiers/repro.log`.

## Expression-bodied indexer override identity and dispatch

The indexer inconsistency found by modifier validation was a real dispatch bug.
An expression-bodied derived indexer getter was not counted by the binder's
hasGetter test, so override candidate validation did not populate overriddenGetter.
The expression-body path also omitted SetOverriddenMethod. A base-reference call
returned 2 rather than the derived result 12 in the reduced runtime test.

Indexer binding now counts expression bodies as getters and records the resolved
base accessor, matching ordinary property binding. Tests cover every block/arrow
base/derived combination, symbol identity in both target selections, nonvirtual
and final base rejection, and four modern .NET dispatch cases. The binding layer
is still C# only; retain this fix when porting it. No target-specific policy or
native encoding changes are introduced. Evidence:
`artifacts/compiler-port/indexer-override/`.


## Parentheses preserve nullable lambda return targets

Macro source-origin translation exposed an invalid null-to-TextSpan conversion
when a nullable-return lambda wrapped its conditional body in parentheses. The
reduced matrix showed the same defect for int and record structs, with and without
a generic enclosing call: four parenthesized cases failed and four unparenthesized
cases passed. Parenthesized binding consulted only the scoped target stack, losing
return context recoverable from the enclosing expression body. It now forwards
GetTargetType's full contextual result to its inner expression.

Fourteen focused and adjacent lambda tests pass, including modern .NET runtime
branches and a neoCLR-selected semantic check. The original source-origin mapping
lambdas now emit without changing their conditional expressions. The shared binder
is still unported, so this bootstrap compiler correction must carry into its future
Raven translation. No new syntax or target-specific rule is introduced. Evidence:
`artifacts/compiler-port/macro-context/lambda-*.log` and `emit-fixed.log`.


## Block results preserve closure storage

Macro source-origin parity exposed a captured TextSpan returning its default value
from a conditional lambda. Binding correctly retained the capture. The CLI emitter's
block-result optimization nevertheless reused a local slot instead of reading the
closure field. It now checks captured storage before reusing a local; the ordinary
expression emitter loads captured values through their owner. This also applies to
non-nullable block results and captured state-machine storage.

The reduced runtime regression covers generic and non-generic calls, parentheses,
and nullable/non-nullable returns. Eighteen focused lambda tests pass on modern
.NET. The emitter is not yet ported to Raven, so its eventual translation must
retain this check. This is a CLI emission correction, not a target language rule;
neoCLR's portable lowering uses its own capture loads and does not have this local
slot optimization. Native execution has not been tested. Evidence is under
`artifacts/compiler-port/macro-context/capture-*.log`.


## Out assignments in returned branch expressions

The freestanding macro invocation port forwards an out name through every arm of
an expression-bodied match. Binding incorrectly reported RAV0269 because its out
analysis handled match statements but not match expressions. The reduced tests
also exposed unsafe acceptance when only one if/match expression arm assigned.
Analysis now merges normally completing arms, includes successful guard effects,
and preserves branch analysis through parentheses and conversions. Throwing arms
do not contribute a normal-exit assignment state, matching match lowering's
throwing fallback. No grammar or editor classification change is involved.

Thirteen regression cases cover forwarded calls, explicit assignments, missing
assignments, guards, parentheses, exceptions, modern .NET caller-storage behavior
and neoCLR-selected semantic analysis. Ten failed before the fix. All 92 focused
and adjacent out-parameter cases pass afterward. MethodBodyBinder remains C# only;
retain this shared semantic fix in its future Raven translation. No native runtime
execution is claimed. Evidence: artifacts/compiler-port/match-out/.


## Qualified namespaces during recursive partial base binding

Full-port validation at dcef7e37f rejected SourceNamedTypeSymbol.Arrays explicit
IArrayTypeProvider members. Two isolated diagnostic snapshots showed that the
explicit qualifier selected the correct source interface, but the qualified base
entry initially failed to resolve and succeeded only after diagnostics had already
been reported. The containing type therefore temporarily omitted that interface.

A reduced regression needs a partial class, a qualified interface base and a base
class method returning the derived class. Reversed declaration order plus an early
member query reproduced RAV0314; the other three initial variants passed. Qualified
lookup now resolves the complete namespace prefix before attempting nested-type
lookup, avoiding the premature declaration re-entry. Existing namespace-versus-type
lookup paths and generic nested-type fallback remain in place. The binder has not
yet been ported; retain this correction in its Raven translation.

Both core builds and 139 focused/adjacent tests pass. Coverage includes eight order/
spelling/query variants, two modern .NET interface-dispatch cases and a neoCLR
semantic case. No native execution is claimed. Diagnostic-only runs were stopped
after capturing their evidence, with their patches/logs preserved separately; they
are not successful full-build validations. Evidence:
artifacts/compiler-port/partial-interface-identity/, interface-trace-faddfb410/
and interface-shape-trace-faddfb410/. A clean full integration remains required.


## Constant evaluator port: decimal overflow and pattern line boundaries

Seven direct conversion regressions showed floating-point NaN, infinity and
out-of-range finite values throwing OverflowException from TryConvertToDecimal.
Both sources now catch that conversion failure locally and return false, letting
binder callers report their existing conversion diagnostics. Ordinary decimal
conversion remains unchanged. This evaluator is shared by target configurations;
no backend-specific conversion policy or native runtime validation is introduced.

The Raven translation also reproduced RAV1023 after an expression-bodied method
ending in a type-pattern test. Three reduced parser regressions (simple, disjunctive
and function types) showed the following private modifier consumed as a designation.
Both PatternSyntaxParser implementations now check the line break before optional
type-pattern designations, matching the existing whole-pattern designation rule.
This is a shared parser fix; editor token kinds and TextMate rules need no changes.
Focused shared parser contracts additionally verify that the next modifier remains
unconsumed. Evidence: artifacts/compiler-port/constant-evaluator/.


## Canonical sequence identities during macro-context porting

Two reduced tests confirmed that unrelated generic classes named IEnumerable or
IAsyncEnumerable were treated as sequences by the old simple-name predicate. Both
sources now compare candidate original definitions with compilation-selected
interfaces through SequenceTypeServices. Explicit runtime iteration contracts
select their configured assembly/interface identities instead of falling back to
.NET names. Character-type selection remains compilation-owned. Array, nullable,
literal and first-match behavior is preserved. This shared semantic correction
benefits completion and macro fragment local inference. No native execution or
full protocol conformance is implied by element inference. Evidence and failing
before logs: artifacts/compiler-port/sequence-types/.


## Visibility of implemented interfaces

The complete macro-context draft exposed RAV0501 when public TokenTreeMacroContext
implemented the internal MacroFragmentParser contract. Four reduced cases (class,
struct, record class and record struct) failed before the correction. Concrete
types may implement a less-visible interface, as in C#; inheritance between
interfaces and a class's base-class relationship still require sufficient
accessibility. The shared declaration binder now distinguishes these cases.
Ordinary access checks when naming a private or inaccessible interface remain in
place. TypeDeclarationBinder is not yet ported; preserve this correction in its
Raven translation. Evidence: artifacts/compiler-port/interface-accessibility/.


### Bootstrap metadata duplicates during imported type lookup

The full Raven source build exposed false RAV0305 diagnostics for ExpressionSyntax
when the same assembly reference also supplies the bootstrap definitions. A
reduced test passes without the bootstrap reference and fails with it. During
early completion, metadata canonicalization intentionally avoids source binding;
merged namespace enumeration consequently retained both the source type and its
metadata counterpart, preventing matching-arity import selection. Filter the
metadata counterpart by full metadata name when an already-declared source type
exists. Do not re-enter completion or qualify names in the translated compiler.
Regression coverage asserts source-symbol identity as well as diagnostics.
This is shared binder behavior; no target-specific mapping changed. The binder
has not yet been ported, so there is no duplicate Raven implementation to update.


## Synthesized nullable-value literals during token-info porting

Fragment-local token lookup exposed invalid CLI code: a synthesized nullable
TextSpan null guard stored a reference null into nullable struct storage, causing
the .NET JIT to crash. The bound literal already has its nullable storage type,
but the emitter inspected only its optional converted type. Fall back to the
bound type when choosing default-value versus reference-null emission. Keep the
Raven algorithm unchanged. The emitter is not yet ported; its future translation
must retain this correction. Native nullable-value emission remains a documented
capability gap rather than a different equality rule.


## Constructor-injected macro adapters and local partitioning

The immutable full-port build at `983b1021e` failed because the compiler's own
MethodMacroExecutorAdapter implements IMacroExecutor but requires constructor
arguments. Lexical interface detection moved it into the local macro partition,
where it lost access to ordinary internal helpers and produced RAV0500/RAVM003.
Both classifiers now check for an implicit or explicit parameterless instance
constructor shape before automatically selecting a contract implementation.
Explicit LocalMacro markers retain their helper-selection semantics. Primary
constructors, optional parameters, static initialization and initializer blocks
are distinguished from actual parameterless constructors.

Focused cases fail before the correction, and a .NET execution regression proves
that a constructor-injected executor remains in the runtime assembly with its
internal helper dependency. Shared classification tests execute against the C#
and Raven sources. A source audit reports no macro partitions across 533 current
Raven compiler source files outside build outputs. This is shared compiler phase
selection, not target-specific nullable/exception policy; no native execution is
claimed. No grammar or highlighting change is required, and the website's authoring
source is updated without RavenDoc generation. Evidence: artifacts/compiler-port/macro-construction.


## Port finding: overload ambiguity depended on declaration order

Candidate selection previously retained one provisional best method plus an
ambiguity list. A later method beating the provisional best cleared the whole
list without comparing against its other members. Shared permutation tests
failed in three orders; a real three-overload example selected a method in one
order and reported ambiguity in the other five. The example uses crossed
parameter preferences across two inheritance chains. Both C# and Raven now
compare the priority-filtered set and retain candidates not defeated by another;
comparison cycles conservatively remain ambiguous. This is shared selection
behavior, not a .NET-specific workaround. Tests inspect diagnostics, symbol
candidates and direct selection contracts. No new syntax or grammar is involved.


## Port finding: static data and same-named values

CompilationOptions exposed `PerformanceInstrumentation.Disabled` binding to the
instance property instead of the same-named type. Extend the enum-constant rule
to static fields/properties of the matching type. Runtime tests verify the getter
is not invoked; shared binder tests cover neoCLR semantic selection with host
references. A differently typed property remains an instance receiver, including
cold symbol queries before diagnostics: those queries now bind the collision in
member context instead of publishing an available type name. Binder and
SemanticModel are still C#; carry both fixes into their eventual Raven ports.

The same slice fixes `WithTargetCoreAssemblyName` ignoring an explicit unit-contract
argument in both source implementations. Omitted/null arguments preserve the
existing selection, while `WithRuntimeUnitContract(null)` clears it. Shared option
contracts execute against C# and emitted Raven. See the compilation-options entry
in [port progress](raven-port-progress.md) for validation evidence and limits.


## Port finding: qualified property patterns consumed header bodies

The runtime-contract port exposed `if value is not Namespace.Type { Member: not
null } { ... }` being parsed as a member-value constant followed by a statement
block. Expression-bodied uses and explicitly grouped patterns already worked.
Both parsers now redirect a qualified name followed by a property clause to typed
pattern parsing, reusing the expression already parsed. Empty/identifier-only
bodies retain their prior meaning. Regression contracts cover positive/negative
qualified and generic heads and following-body ownership; .NET execution checks
matching, nonmatching and null-property cases. See port progress for validation.

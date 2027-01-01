# Semantic Analysis API

Symbol interfaces use unprefixed names such as `Symbol` and `TypeSymbol`; see the
[symbol contract migration](symbol-contracts.md) for compatibility details.

Semantic analysis is orchestrated by the `Compilation` and its per-tree
`SemanticModel`. Together they resolve symbols, infer types, track diagnostics,
and expose higher-level views such as operations.

`Compilation.OverloadResolutionLogger` exposes the optional logger selected
by `CompilationOptions.WithOverloadResolutionLogger`. Overload resolution
reports to that same instance. Passing `null` in a new options snapshot
disables logging for compilations created with that snapshot.

When a collection literal targets a builder-backed collection without an
insertion method, binding uses the builder's element type for each ordinary
element. For example, in `let people: ImmutableList<Person> = [.("Ada")]`,
the constructor shorthand binds to `Person`. Spread sources still bind as
sequences without an expected element type.

Namespace lookup uses the logical name of each identifier. For example,
`module @match` contributes the name `match`. In neoCLR source-core builds,
the compiler declares namespace values after it selects the source Object
root. Both passes use the same namespace symbol, including for escaped names.

When a type annotation fails to resolve, the binder reports the first
underlying failure at the nested type that caused it. For example, given
`Box<A, B>`, the annotation `Container<Box>` reports RAV0305 on `Box` and
specifies that two type arguments are required. The enclosing type argument
does not add a second diagnostic for the same failure.

When binding storage annotations, the compiler validates array elements
inside nullable types and generic arguments as well as at the outermost
level. A ref-like array element produces `RAV2812` and an error type for
the storage location. Generic constraint diagnostics alone preserve the
resolved signature so later source declarations can complete it.

Incremental binding looks for a current result before consulting a reused
tree or a matched executable owner. Detached syntax nodes have no tree
identity and cannot read or publish these descriptors. Callers continue to
use the ordinary semantic model queries for attached nodes.

For a lambda, a cached binding root must match the lambda itself or one
of its ancestors in the current tree. An edit can move a method and leave a
statement of the same kind at its old position. If the cached span and kind
do not match the current ancestor chain, the model finds the binding context
again and records its current span.

The same ancestry check applies to statement and contextual binding roots
and executable owners. A parent binder anchor must be a strict ancestor.
An extended query can request an enclosing executable body or control
statement. It leaves the cached statement-only result untouched so the
order of these queries cannot change the chosen scope.

---

## Recursive type resolution

The instance binder supplies lexical context, including its parent scopes,
imports, containing symbol and diagnostic bag. The internal `BinderRuntime`
contract supplies compilation options, assembly identity, symbol lookup and
accessibility checks. The C# compiler implements it on `Compilation`. Target
capabilities still come from the selected type binding runtime. This division
keeps namespace and generic candidate selection common across targets.

The binder carries the same substitutions, import scopes and lookup policy
through nested type syntax. It skips grouping parentheses before resolving
a type. Each successful type passes through the target's normalization
hook once, before the compiler checks the nullable value type policy.
A projection can replace the type and its named definition while retaining
the resolved generic arguments. Failed lookups bypass projection so that
their original issues reach the enclosing type.

A query captures the selected runtime once. Built-in type syntax skips
scope collection. For other types the binder combines the declaration's
type parameters with supplied substitutions before resolving any nested
arguments. `SubstitutionPrecedence.BinderWins` keeps a conflicting local
type parameter. The default keeps the explicit substitution.

An explicit `ImportedScopesOverride`, even an empty one, bypasses local
and namespace binder searches throughout the query. Metadata lookup
remains available. During suppressed declaration completion, namespace
lookup can declare an indexed source member by name before enumeration
and consults metadata without completing unrelated declarations.

Partial type compatibility uses the declared parameter names in source
order, including generic interfaces and unions. Diagnostics for conflicting
`ref` or `readonly` modifiers identify the part that differs from the primary
declaration. A matching part does not inherit another part’s diagnostic.

When source lookup declares an enclosing type, it also registers types
inside nested interfaces. Completing source declarations preserves the
original symbols, including their containing types and generic arity.

For a partial union, `GetDeclaredSymbol` returns the same `UnionSymbol`
for each declaration, including unions nested in partial classes.
`DeclaredCaseTypes` combines the parts in compilation order. Each case
points back to that union, which owns one `DiscriminatorField`.

For a parenthesized partial union, `MemberTypes` and `Variants` include
alternatives from every part in compilation order, regardless of which
declaration is queried first. They expose the non-null content types.
`ContentMayBeNull` is true if any part allows null. Each payload field
retains its declared storage type.

For a union with attached macros, `GetDeclaredSymbol` on the authored
union returns the owner of the expanded cases and members. A replacement
that changes only the base list preserves the authored case symbols.
Diagnostics check the effective body and introduced members, so a removed
case no longer needs a symbol to bind its attributes.

Union cardinality diagnostics use the form of the expanded declaration.
When a macro replaces a case-based union with a parenthesized union, the
authored source has no type list to highlight. In that case `RAV2117`
points to the original union identifier. For partial unions only the first
part in compilation order reports the diagnostic.

For a computed union property, `GetDeclaredSymbol` returns the property
listed by the union’s `GetMembers`. Its getter and setter each appear once,
regardless of whether diagnostics were requested first. A bodyless accessor
requires storage and triggers `RAV2115` even if the other accessor has a body.

`UnionCaseTypeSymbol.ConstructorParameters` includes by-reference inputs.
Only stored inputs produce getter-only properties and corresponding
`Deconstruct` outputs. A case with no stored inputs has no synthesized
`Deconstruct` method.

A generic union case declares the type parameters referenced by its payload,
in order of first use. For example, in `Choice<T, U, V>`, a case with payload
`(left: U, right: T)` has parameters `U` and `T`. The tuple elements refer to
those case parameters. Reusing `U` in another payload position reuses the
same symbol. Function signatures contribute parameter types before the
return type.

## Union and intersection type binding

Union binding resolves all alternatives before requesting a runtime type.
A failed alternative contributes its own diagnostic followed by any nested
issues, in source order. The default .NET target looks up a generic union
carrier of matching arity. The neoCLR target validates the resolved
alternatives before constructing a structural union.

Both targets accept `where T: A & B`, including nested parentheses. On
.NET this expresses multiple constraints. Standalone intersection types
are **neoCLR only**. Intersection binding stops at the first invalid or
unresolved constituent.

## Tuple and function signatures

Tuple elements and function parameters resolve in source order using the
enclosing type parameter and import scopes. Function binding also resolves
the return type after a parameter fails. Each failed component contributes
its own issue followed by its nested diagnostics. Only complete signatures
reach the compilation's target-specific type factories.

A tuple-valued parameter such as `((x: int, y: string)) -> bool` occupies
one parameter slot. Its labels belong to the tuple. The function itself
has no parameter names.

## Element types

Array, by-reference, pointer and nullable type binding retain an
unsuccessful element's diagnostics and ambiguity candidates. Each
enclosing type adds its issue at the element syntax. Successful array
binding applies rank specifiers from left to right, preserving fixed
lengths for single-dimensional ranks. Declarations and type expressions
share array construction and pointer element selection.

## Type lookup scopes

Each type lookup collects its own ordered list. The nearest imports come
first, followed by ancestor imports, the root namespace, global lookup
roots and nested namespace declarations from outermost to innermost.
Only repeated references to the same symbol are removed. A scope that
inherits a namespace contributes no additional namespace entry.

During declaration suppression the lookup visits the source and reference
roots individually. Otherwise it uses the merged global namespace. The
next query observes changes to imports and suppression without altering
the list held by a previous query.

## Simple type identifiers

The binder checks type parameter substitutions before ordinary scope
lookup. A local alias retains its identity. If the local declaration
requires type arguments, the binder tries accessible and imported
nongeneric declarations before reporting an arity mismatch. The failure
retains the original definition and identifier syntax. Multiple matching
imports instead produce an ambiguity with their candidate symbols.

**neoCLR only** — With the native `Self` contract enabled, `Self` takes
precedence over substitutions. It refers to the runtime self type in an
interface and to the owning type with its own parameters in a generic
class. The default .NET target uses ordinary name lookup for `Self`.

## Qualified type lookup

The binder walks namespaces and nested types before falling back to a
dotted metadata name. An explicit arity applies only to the last segment.
Zero uses the unsuffixed metadata name. With no requested arity, a
non-generic definition wins over generic alternatives across the supplied
import scopes, including `TypeResolutionOptions.ImportedScopesOverride`.
Generic candidates remain available for diagnostics when there is no
non-generic match.

Repeated imports of the same definition count once. Distinct terminal
definitions that survive source and metadata identity selection remain
ambiguity candidates, even when a single scope supplied them.

For a qualified type annotation, the binder probes a namespace before
trying the left operand as a type. This avoids re-entering an incomplete
base declaration. Nested lookup examines the selected owner's members
once and keeps the owner substitutions. A unique wrong-arity definition
is available as `ResolvedNamedDefinition` on the failed result, so the
diagnostic can identify the expected number of arguments. If several
definitions have different arities, the binder does not guess one.

## Imported generic names

Import binding and early semantic lookup use the terminal identifier and
its written arity. Lookup preserves identifier values in qualified names,
including spaces inside backticks. A fully omitted argument list selects
an open definition. A partially supplied list remains incomplete. Closed
generic aliases still bind their arguments before construction.

Preliminary member signatures distinguish nested and namespace declarations
of the same name by arity, regardless of declaration order. An open import
such as `import Contracts.Pair<,>` can select a source definition in another
file before its members are complete. Import binding uses available source
declarations first and retries deferred source imports after declaration
discovery. Global imports come from the current compilation snapshot.

## Generic name binding

A generic name selects an accessible definition by identifier and arity,
then checks imports if needed. Missing and ambiguous names stop lookup
before argument binding. Open names such as `Pair<,>` return the definition
without resolving the empty slots.

On .NET, `ReturnType<T>` follows ordinary generic lookup. **neoCLR only**
— When the target enables result projection, a structural function yields
its return type, with void mapped to unit. A function-constrained parameter
retains a projection until substitution. Invalid operands retain their
nested diagnostics.

## Generic argument resolution

The binder collects type arguments in source order. A successful argument
list can be empty and needs no framework type to represent success.
Construction only proceeds after all arguments resolve. A failed list
exposes no partial arguments and retains nested failure details in source
order. An ambiguous argument carries its candidate types on the issue for
that argument, independently of ambiguity in the outer name.

After resolution, explicit type and method arguments share constraint
validation. Each failed bound uses the location supplied for its argument.
Candidate filtering can stop at the first unsatisfied bound. The binder
asks `MethodConstraintServices` to check substituted bounds so that the
selected runtime can apply its own `Self` semantics. Simple constraints
such as `class` and `struct` need no substitution map.

## Constructed nested types

For `Outer<int>.Middle.Inner<string>`, the symbol for `Inner` has one local
argument, `string`. Its containing type `Middle` has no local arguments and
still belongs to `Outer<int>`. A member declared on `Inner` that uses the
outer parameter therefore exposes `int` in its substituted signature.

Generic construction checks the local arity before consulting runtime array
policy. The binder and reflection loader use `GenericTypeConstructionServices`
for the error symbol, array shape recognition and array creation. The
compilation supplies those services for the selected target.

## Type parameters in nested declarations

Type lookup walks from the innermost method or type toward its enclosing
declarations. The nearest declaration of a name wins. An import override
changes the namespaces and types searched for names without removing
lexical type parameters. For explicit substitutions, `BinderWins` retains
a parameter from any visible enclosing declaration. The default
`OptionsWin` gives the supplied substitution priority.

The walk stops after collecting the parameters of a direct nested case
of a generic sealed hierarchy. This rule also applies in a method body
inside the case. An ordinary nested helper still sees the root's parameters.

## Building a compilation

Create a `Compilation` by supplying syntax trees (and optional references):

```raven
import Raven.CodeAnalysis.*
import Raven.CodeAnalysis.Syntax.*

let tree = SyntaxTree.ParseText(source)
let compilation = Compilation.Create("App", [tree])
```

Compilations are immutable—`AddSyntaxTrees`, `AddReferences`, and
`WithAssemblyName` return new instances that share existing state. Each
compilation manages a binder factory, declaration table, and synthesized symbols
for features such as delegates and the entry point.【F:src/Raven.CodeAnalysis/Compilation.cs†L1-L130】

`GetAssemblyOrModuleSymbol(reference)` can be the first semantic query.
The same applies to `Assembly`, `Module` and `ReferencedAssemblySymbols`.
The compilation initializes its target and imports references before the
lookup returns. Concurrent readers of `GlobalNamespace` wait for setup and
share the same merged namespace, including the source and imported roots.

`ErrorSymbol`, `ErrorTypeSymbol`, `NullTypeSymbol` and `UnitTypeSymbol`
belong to the compilation's current assembly and namespace graph. Setup can
request them while building that graph. Other readers wait for setup to
finish and share one instance of each symbol. If setup fails, a retry
creates fresh symbols so their owners belong to the new graph.

For .NET, `CoreAssembly` initializes and returns the selected reflection
metadata core. `RuntimeCoreAssembly` identifies the runtime core. Native
neoCLR metadata has no reflection core. Use `GetAssemblyOrModuleSymbol`
with the native semantic reference instead.

For ordinary types, `GetTypeByMetadataName` searches source declarations,
then local macro signatures, then referenced assemblies. An explicit
runtime provider controls its special types. During import, a provider
may query types before the source module exists. Such a query searches
only already loaded references. The compiler repeats the lookup once
setup completes, so early results cannot hide a later declaration.

**neoCLR only.** When `AsyncAssemblyName` selects a provider, metadata-name
and special-type queries resolve the same task, builder and state-machine
symbols. If the selected declaration is unavailable, `GetTypeByMetadataName`
returns null and `GetSpecialType` returns an error type. Query order does
not change which assembly owns a declaration.

## Accessing semantic models

`GetSemanticModel` materializes a `SemanticModel` for a specific tree. The
compilation caches models so repeated calls return the same instance. Models are
created lazily when diagnostics, symbol queries, type queries, operations, or
language-service features require them.【F:src/Raven.CodeAnalysis/Compilation.cs†L82-L123】

The semantic model builds the binder chain on demand. Binders own parameters,
locals, labels, pattern variables, bound expressions and diagnostics for their
scope. Semantic queries and diagnostic collection share this state.

Ordinary and incremental queries share one root binder initialization path
per model. The initializing thread can reenter binding without starting a
second initialization. Other callers wait until the root is cached and its
ready flag is published. If initialization fails, the model clears the in-progress
state so a later request can retry.

Ordinary queries can complete source declarations. Incremental binder lookup
suppresses declaration completion during namespace lookup, including while
recovering parent scopes. Both paths use the compilation unit as the root.
Internal callers binding a detached expression must supply its scope when
creating the binder. If no parent can be resolved, binder lookup reports an
`ArgumentException` for `node`. Public semantic queries still require nodes from
the model's own tree.

### Top-level binding

The compilation caches a file's executable statements and function declarations
separately in `FileScopeInfo`. Top-level binding filters declaration-only macro
calls from the executable statements. An explicit `Main` prevents synthesis of
a second entry point. For an empty console program the binder honors the tree
already selected by the compilation, or finds the first eligible tree.

Before declaring global functions, the semantic model caches the top-level
binder for the compilation unit, its executable statements and its functions.
This lets reentrant symbol queries reuse the same scope. Script submissions
place declarations from previous submissions in a separate parent scope.

### Script submission state

Each script compilation publishes its submission state on demand. The semantic
model binds the program before collecting top-level variables and functions
from the same file scope. A later submission inherits visible variables with
their original symbol identity and storage slots. New variables receive slots
starting at the previous submission's variable count. A declaration that shadows
a name changes which variable is visible without reusing the earlier slot.

When a submission references an emitted predecessor, method lookup resolves
the corresponding overload in the referenced assembly. Ordinary compilations
skip submission declaration binding.

## Diagnostics

`SemanticModel.GetDiagnostics` consolidates binder diagnostics, deduplicates
entries, and caches the resulting immutable array. It triggers binding for the
current tree if diagnostics have not yet been collected.

The [diagnostic body pass](../../../src/Raven.CodeAnalysis/SemanticModel.DiagnosticBodies.cs)
coordinates full and incremental traversal. Both paths check parameter
attributes after binding the bodies, when the owning symbols are available.
They validate documentation comments using the syntax tree's parse options.
Incremental collection includes file-level diagnostics outside the spans of
executable declarations alongside diagnostics collected for individual bodies.

The [recursive walk](../../../src/Raven.CodeAnalysis/SemanticModel.DiagnosticTraversal.cs)
uses the same function binder for signature validation and body traversal.
Even when the method symbol is reused, the walk checks type annotations
against the current source. It visits accessor lists before the general
expression case so each accessor body uses its own binder.

When document diagnostics are reused, locations move with the executable
declaration that produced them. A file with runnable top-level code is
one unit, including its nested functions. Elsewhere, individual methods,
functions, accessors and macro declarations can retain independent
diagnostics. An empty set records that an owner has been checked. A missing
entry requires the model to obtain diagnostics again.

At the tree level, `SyntaxTree.GetDiagnostics` provides parser diagnostics. A
compilation's `Emit` and `GetEntryPoint` flows also surface aggregated
information when generating IL or determining the program entry point.【F:src/Raven.CodeAnalysis/Syntax/SyntaxTree.cs†L46-L67】【F:src/Raven.CodeAnalysis/Compilation.cs†L124-L206】

### Entry-point discovery

`Compilation.GetEntryPoint(cancellationToken)` and the internal entry-point
diagnostics query check cancellation before returning a cached result. During
discovery they check again after acquiring the lock, between source models and
while scanning members and candidates. Cancellation is cooperative. It does
not interrupt setup or a wait for the lock.

Both queries share the selected method and diagnostics. The compilation
publishes them together after resolution completes. A later query can retry
if cancellation interrupted discovery. Top-level program synthesis requires
a compilation unit attached to a syntax tree, which identifies the program
in the per-compilation cache.

## Symbol and type queries

For a promoted constructor parameter such as `class User(val Name: string)`,
`GetSymbolInfo` on the name in `user.Name` returns the property before
and after an unrelated edit. A constructor parameter and its property
can share declaration syntax. A cached location alone cannot distinguish
them, so the model resolves the member against its receiver.

When an expression is rebound, type queries must reflect the new binding.
The model invalidates both the direct association and the type fallback
for equivalent syntax at the same tree, span and kind. Symbol lookup uses
the direct association. Diagnostic collection skips results from
non-reporting queries. Callers continue to use `GetSymbolInfo` and
`GetTypeInfo` without managing those associations.

Struct `with` expressions bind to value copying independently of source or
metadata record classification. No clone-method or copy-constructor symbol is
required; the result retains the input struct type. Updates require accessible
instance setters (including init-only setters) or writable instance fields.
The shared lowerer copies the evaluated receiver before applying updates, rather
than using reference-type copy conventions. This needs no new metadata marker. Imported CLI init-only setters retain their
required return modifiers during emission, including metadata-proxy rewriting.

A method on the containing type, including an inherited method, takes precedence
over constructor shorthand for a same-named type. Cold `GetSymbolInfo` queries on
the invocation or invoked name, and `GetTypeInfo` on the invocation, must agree
with diagnostics-first binding. Available-state lookup defers to contextual
binding when it encounters a lexical method group rather than returning guessed
constructor candidates. Scope probing preserves suppression of unrelated source
namespace declaration completion. This is shared compiler behavior for both
targets and introduces no public cache API or metadata encoding.

For a lambda expression, `GetTypeInfo` reports the callable type, a delegate
on .NET or a structural function type on neoCLR. The return type describes
the result of invoking that value. During a cold query a shallow
`LambdaSymbol` may have a provisional return type and no callable
type yet. In that case symbol lookup leaves the expression type unresolved
so contextual binding can infer it. For example, in
`f(value).ContinueWith(x => x.Result)`, querying `x` first must resolve the
same callback parameter as querying `f(value)` first. Both targets share
this rule.

Parameter queries use the lambda that directly declares the parameter.
For a local function declared inside a lambda, `GetDeclaredSymbol` on a
local function parameter returns the parameter owned by the local function.
Querying the outer lambda first leaves this ownership unchanged.

For a lambda directly assigned to an event with `+=` or `-=`,
`GetFunctionExpressionParameterSymbol` can resolve the parameter before
the enclosing body has been bound. It uses the event's delegate signature,
including nullable handlers. For example, hovering `args` in
`editor.TextChanged += (sender, args) => StoreText()` can show `EventArgs`
even when the body never reads the parameter. An earlier error parameter
does not prevent contextual lookup.

`GetFunctionExpressionParameterSymbol` evaluates a lambda parameter’s
constant default even before the lambda body is bound. For example, the
second parameter of `(name: string, age: int = 20 + 1) => age` reports
`HasExplicitDefaultValue` and an `ExplicitDefaultValue` of `21`. This query
uses the same constant evaluator as binding. Conversion diagnostics remain
the responsibility of the binder.

For an enum parameter initialized with `default`, the parameter symbol’s
`ExplicitDefaultValue` is zero boxed as the underlying integral type.
For example, a byte-backed enum produces a boxed `byte` for both `default`
and a named member whose value is zero. The parameter type remains the enum.

Full binding reuses and retires preliminary method symbols by source
declaration, including the syntax tree and span or the corresponding macro
replacement. An overload in another part of a type keeps its own symbol even
when the identifiers have identical offsets. Matching signatures alone do
not establish identity. Duplicate diagnostics and merging a partial method
definition with its implementation are separate steps.

For a namespace-level or nested enum, `GetDeclaredSymbol` returns the
registered enum type. Querying an `EnumMemberDeclarationSyntax` returns
the same constant field exposed by that type’s `GetMembers`, even when
the member is the first declaration queried.

When a declared async method is rebound, state machine lookup uses its
declaration identity. Overloads with the same name and parameter count
cannot share a state machine. The selected target still determines whether
a method without `await` needs a state machine.

For a matched partial method, `GetDeclaredSymbol` on either method
declaration returns the implementation symbol. Corresponding value
parameters also share one symbol, owned by that method. Generic signatures
are compared in the same type parameter context so renaming a type
parameter preserves the pairing.

Before a method body is bound, the preliminary member signature resolves
function types through the target’s function type factory. It also exposes
the same collector type and `IsVarParams` flag as the bound declaration.
For example, `values: int ...` exposes the configured list of integers
(or an array when the list interface is unavailable). Full binding reports
invalid variadic declarations so early queries do not duplicate diagnostics.

Variadic parameter declarations use the same element lookup as calls.
For `params`, a type without a supported collection shape reports RAV0924
and the parameter symbol has `IsVarParams` set to false. With a trailing
`...`, that type instead becomes the element of the collector. The runtime
contract supplies the list interface through special-type lookup.

Conditional member calls such as `value?.Items<string>()` supply the same
explicit type arguments to overload resolution as `value.Items<string>()`.
This includes methods with no value arguments from which to infer the type.
The conditional result still follows the receiver's lifting rules.

Generic invocation queries infer a synchronous lambda's result from its body
when the delegate result is a still-unfixed method type parameter. The binder
preserves parameter hints without converting `match` arms prematurely to that
placeholder. Lexically declared type parameters remain authoritative targets,
even when a called method uses the same parameter name. `GetSymbolInfo` must
return the same constructed method and result type before or after diagnostic
collection. This uses binder-owned inference and introduces no public cache API,
metadata encoding, or target-specific rule.

Named function and method parameter signatures resolve an omitted annotation
from a nominal deconstruction pattern's type syntax. Explicit annotations take
precedence. The owning signature binder supplies the same `ParameterSymbol.Type`
for cold semantic queries and diagnostic binding; extracted designations remain
`LocalSymbol`s. This adds no public API or metadata encoding. Positional patterns
such as `(let id): SubmitOrder` use their annotation and can deconstruct a single
component. Editor consumers continue to use normal symbol/type queries; no new
TextMate tokens are needed.

Function-expression parameter destructuring is checked for total coverage after
the input type is resolved. Refutable patterns produce compiler error `RAV1618`,
including nested sequence requirements. Fixed-length array shapes and rest-only
sequence patterns are analyzed against their input types; sequence syntax is
not rejected as a category. Binding still supplies local symbols for editor
queries on an erroneous parameter, and cold symbol queries must not suppress
the diagnostic when diagnostics are subsequently requested. This validation
does not change the emitted input parameter list or add runtime mismatch checks.

`GetSymbolInfo` retrieves the symbol associated with a syntax node by binding the
node (or using cached results). For declarations, `GetDeclaredSymbol` first consults
available source symbols. Property and event lookup prefers a matching
syntax tree and span. Both `set` and `init` resolve to the property's
`SetMethod`, with `MethodKind.InitOnly` distinguishing an initializer.
Method lookup prefers a completed signature over a matching provisional one.

When resolving an initializer body before its declaration, the semantic
model first checks for a registered constructor. Recovery searches static
and instance constructors separately. An overloaded indexer requires a
matching syntax tree and span even if only one candidate is available.

Operators and conversions in a generic extension carry the extension’s
type parameters on the method. Declaration lookup counts these parameters
when matching the method. Querying an operand first returns the same
parameter instance exposed by the method’s `Parameters` collection.

For a delegate declaration, `GetDeclaredSymbol` returns the delegate type.
For a parameter in its signature, the same API returns the parameter owned
by the delegate’s `Invoke` method. This holds for nested delegates and for
queries made before diagnostics.

For a generic type or method, `GetDeclaredSymbol` on a type parameter
returns the corresponding symbol in the owner's `TypeParameters`.
For example, the method `Map<U>` in an extension of `Box<T>` has type
parameters `[T, U]`. Querying the declaration of `U` returns the second
symbol. Both static and instance methods carry the receiver type
parameters. Only instance methods have a synthetic `self` value parameter.
A query can start with the last parameter before requesting the owner or
running diagnostics. The semantic model records the same symbol for
subsequent queries.

When a query declares a source type or namespace function on demand, each
enclosing namespace contributes its identifier value. For example, a class
inside `namespace Outer { namespace @match { ... } }` belongs to `Outer.match`
even before diagnostics run.

When lookup reaches the declaration table, the symbol factory publishes
one binding result per declaration key within a compilation. Concurrent
queries share that result even when the binder returns no symbol.
`GetTypeInfo` has overloads for expressions and type syntax, returning both
the inferred and converted types when available.

Within one compilation, querying a declared constructor, operator or conversion
parameter returns the parameter owned by its method. Its default value and type
shape, including tuple labels, are available before collecting diagnostics.
Incremental binding checks the new declaration and its resolved signature before
reusing a parameter.

These query APIs are non-reporting. They may bind narrowly to answer the
requested question, and the result may be reused by later queries, but they should
not publish compiler diagnostics or make analyzer results depend on diagnostic
collection order. If a query needs semantic meaning, prefer the public semantic
API that owns that meaning instead of reading binder caches directly.

Do not compare returned symbols by object reference. Lazy binding, diagnostic
binding, operation creation, metadata loading, and future incremental snapshots
can return different `Symbol` instances that represent the same declaration or
metadata member. Use `SymbolEqualityComparer.Default` for equality, hash sets,
dictionaries, distinctness, and comparisons with well-known symbols unless a
specific API documents otherwise.

Field and property initializer expressions bind with the declared member type as
their target. For example, if a constructor call produces a box with an implicit
conversion to an integer, querying the call returns its object creation operation.
Its `TypeInfo.Type` is the box type and its `ConvertedType` is the integer type.
These answers are available before collecting diagnostics.

Closure-aware tooling can query capture data directly from `SemanticModel`:

- `GetCapturedVariables(Symbol)` and `GetCapturedVariables(SyntaxNode)` return
  the symbols captured by local functions and lambdas.
- `IsCapturedVariable(Symbol)` reports whether a local/parameter is captured by
  any closure in the current syntax tree.

When a local function is declared inside a lambda, querying the function
by syntax or method symbol returns its own captures. For example, if the
function reads a lambda parameter and the lambda separately reads a method
parameter, only the lambda parameter appears in the function's capture set.
This holds before and after collecting diagnostics.

A local function also captures the enclosing variables it needs to call another
local function or convert it to a delegate. Declaration order does not affect
this set. A callee's own parameters and locals belong to that invocation.

On .NET, escaping delegates retain their invocation's captured locals. Two
delegates created in the same invocation can observe each other's writes to a
shared local. Delegates created in different invocations keep separate storage
for locals declared by that invocation. A nested function can use the type
parameters of its enclosing methods even when it captures no values.

These APIs are used by the language server hover experience to annotate closure
information for function declarations and variable references.

These APIs cooperate with the binder hierarchy described in the semantic binding
architecture notes. Binders chain by scope so lookups naturally fall back to
parent contexts while preserving local information.【F:docs/compiler/architecture/semantic-binding.md†L1-L64】

### Diagnostic query lifetime

The semantic model caches complete diagnostics and document diagnostics
separately. Both queries honor cancellation before returning cached results,
including when the caller already holds semantic access. A canceled cache
read leaves the previous result available.

A macro may query diagnostics while its owning model is collecting them.
On the collecting thread, a nested request without a completed result
returns an empty list. This temporary result never enters the cache.
The outer query continues collecting diagnostics and publishes the completed
result. A nested request with a completed result can still reuse it.

### Document diagnostic ownership

Document diagnostics and workspace analyzers first check whether the
compilation owns the requested syntax tree. An owned tree selects only
itself, including when several inputs have the same path or the parser's
default path `file`.

For a document containing both local macros and consumer code, repeated
partitioning of the same authored tree returns the same pair of syntax
trees. The compiler holds the pair through a weak key so this reuse does
not keep the authored tree alive. The compiler checks projection identity
first. For a reconstructed tree without shared identity, it compares source
content and prefers an equal path among matching candidates. If several
reconstructed candidates have identical content and path, the first match
wins. A path alone does not select all documents with that name.

### Local macro diagnostics after edits

When a consumer edit preserves the local macro partition, diagnostics
for an authored declaration follow the corresponding macro tree in the
current compilation. This also applies when a sibling macro compiled
successfully. File identity comes from the partition order, so equal
paths do not merge diagnostics. Diagnostics without a matching source
keep their original location.

An unresolved name on a macro source tree becomes RAVM003 only when
checking that tree alongside consumer code resolves the name at the
same location. An unrelated generated tree cannot establish this cycle.
Combining signature and emission diagnostics preserves equal messages
from different files. Within a single file, matching across generated
and authored projections still uses descriptor, severity and arguments
because lowering can move the diagnostic span.

### Macro identities

When a macro reuses authored syntax, the semantic model pairs occurrences
in source order across replacement roots. The original root maps to the
first replacement root. Reusing the same green node at another position
or in a different tree does not transfer a replacement or a generated
member’s containing type to that occurrence.

`MacroSymbol.Name` is the declared short name. `MacroSymbol.CanonicalName` includes
the complete containing namespace or logical module path: a macro `Identity` in
`Outer.Inner` reports `Outer.Inner.Identity`. A global macro reports `Identity`.
This shared semantic identity is independent of symbol display-format settings;
it uses the namespace's complete name rather than its short display text.
The same rule applies to .NET namespace declarations and neoCLR module declarations.

Local macro lookup accepts qualified names with either `.` or `::`. An
alias is unqualified and follows the same scope rules as the declared
short name. Both forms require matching generic arity. Only an attached
macro in attribute syntax accepts the optional `Macro` suffix. Two matching
declarations make the name ambiguous, even across files.

### Symbol facts helpers

Target-typed member access resolves a declared enum field before inherited
static methods of the same name. For example, a pattern written as `.Equals`
binds to the scrutinee enum's `Equals` field.

A bound conjunction reports variable bindings from both operands in source order.
Bound-tree walkers traverse the pattern and its guard operands, including range
endpoints and nested union-member patterns. Starting at a pattern through the
expression entry point follows the same traversal as starting at the pattern.

Pattern coverage follows type aliases when checking literal membership, Boolean
exhaustiveness and type-parameter constraints. A cyclic alias cannot establish
coverage or compatibility. Boolean exhaustiveness requires both literal values. Integral range and comparison
patterns use the full domain of the scrutinee, including unsigned 64-bit
values above `long.MaxValue`. A reversed interval covers no values. An integral `!= value` pattern covers the
complement of that singleton within the scrutinee domain.
Missing interval patterns use `..=` for a closed upper bound and `low..` for an
open end. Character endpoints use Raven literal escaping.

Sealed hierarchy binding compares resolved type definitions when checking
a `permits` clause. Two different namespaces may each contribute an `Item`.
Listing one does not authorize the other (RAV0335). Listing both retains
both symbols in `PermittedDirectSubtypes`. Listing the same definition
twice produces RAV0337.

The compiler discovers implicit direct subtypes in the declaring file.
For explicit `permits` clauses it checks direct inheritance after all trees
have declared their base types. This lets a declaration name a subtype in
another file regardless of the order of syntax trees in the compilation.

For sealed hierarchies, `GetDiagnostics()` reports RAV2110 only for leaves
that remain partially covered after considering all arms. A later total
pattern for the same leaf suppresses that warning even if another leaf
is missing. RAV2100 still identifies the missing case.

`GetMatchExhaustiveness` accepts prefix and postfix match expressions and
match statements from the model's own syntax tree. A detached node or one
from a different tree raises `ArgumentException` before binding, even when
both trees contain identical text. Concurrent queries on one compilation
share the same `NullTypeSymbol` instance.

Match exhaustiveness queries retain the language's declared-member completeness
rule for enums. Even with `IgnoreCatchAllPatterns`, an exhaustive result does not
prove that removing a defensive enum fallback preserves behavior for unnamed
integral values. The binder's redundant-fallback diagnostic separately checks
runtime coverage by preceding arms. Code fixes must use that diagnostic rather
than infer reachability from `IsExhaustive` alone.

The match code fix locates the nearest enclosing match separately in
the document and semantic model. It groups missing cases into one edit,
using the local line ending and existing arm indentation. Given a
redundant catch-all diagnostic, it rechecks the remaining cases. If one
specific case remains, it can replace the pattern and retain the body.
If several cases remain or the missing pattern is `_`, it leaves the
catch-all in place. Removing a redundant arm preserves neighboring text.

`MatchExhaustivenessInfo` and `MatchExhaustivenessOptions` are readonly record
structs. Result equality compares both flags and the missing cases in order
using ordinal string equality. A default missing-case array remains distinct
from an explicitly empty array.

Sealed case lookup follows generic constraints to the hierarchy definition and
retains the constructed hierarchy for type argument projection. Direct case
names use ordinal comparison. A recognized hierarchy can have no matching case.
For exhaustiveness, a concrete root contributes its constructed type. Closed
intermediate branches contribute their concrete cases, while an open branch
requires coverage of the branch itself. Generic case arguments are inferred
from the implemented hierarchy, including through intermediate bases or
interfaces. Repeated uses of a case parameter must agree.

The compiler exposes relationship helpers in `SemanticFacts` for advanced
analysis scenarios. `IsDerivedFrom` walks base types (including type-parameter
constraints) while `ImplementsInterface` traverses the interface closure (and
considers interface identity), and both accept optional
`SymbolEqualityComparer` instances so tooling can align with Roslyn's equality
semantics when desired. Array types mirror Roslyn's behavior by surfacing their
single-dimensional `IList<T>`/`IReadOnlyList<T>` contracts directly on the array
symbol, letting the helpers observe Roslyn-style constructed interfaces via the
array's element type.【F:src/Raven.CodeAnalysis/SemanticFacts.cs†L1-L120】【F:src/Raven.CodeAnalysis/Symbols/Constructed/ArrayTypeSymbol.cs†L1-L137】
A repeated base or type parameter ends that search path. Other declared bounds
can still establish the requested base, including when a constraint cycle is
present during analysis of incomplete source. The same cycle handling applies to
interface constraints. Variant interface conversions preserve the direction of
reference nullability and require a reference conversion between arguments.

`SatisfiesNamedTypeConstraint` uses these inheritance and interface checks.
For example, if `T` is constrained to `U` and `U` to a class or interface,
`T` satisfies that bound too. A union argument must satisfy the bound for
every alternative. An intersection bound (neoCLR only) requires every constituent.

## Source locations after lowering

The semantic model preserves original source associations when lowering
rewrites a bound tree. A synthesized node can share a source location with
one of its children. The model prefers a span distinct from the enclosing
fallback, then a contained span, then the longer span and finally the earlier
one. Without a source-bearing child it uses the enclosing fallback.

Reverse lookup can match equivalent syntax nodes by kind and span within
one syntax tree. The same span in another document cannot establish a match.
Consumers can continue to query the semantic model using source syntax.

## Operations

For syntax-agnostic analysis, call `SemanticModel.GetOperation`. The semantic
model caches realized operations and uses `OperationFactory` to translate bound
nodes into `Operation` instances that mirror Roslyn's shape. The dedicated
[Operations API](operations.md) document covers the available kinds, caching
behavior, and current limitations.【F:src/Raven.CodeAnalysis/SemanticModel.Operations.cs†L1-L45】【F:docs/compiler/api/operations.md†L1-L55】


### Generic extension accessor receivers

An extension accessor owns the type parameters projected from its container.
For an extension on `(first: int, second: T)`, the getter’s receiver retains the
tuple names and its second element refers to the getter’s own `T`. This holds
whether callers query the declared property before or after diagnostics.
Property and indexer accessors use the shared type substitution logic when
projecting the receiver, including parameters nested inside structural types.

### Incomplete extension properties

Source extension property and indexer symbols retain their declared type while
accessors are being attached or when invalid source leaves them absent. Diagnostics
and duplicate-member checks may query these symbols during declaration recovery;
such queries must not throw merely because there is no getter or setter yet.
Once present, accessor types remain authoritative, including constructed generic
accessor substitutions. This is compiler-owned recovery state, with no additional
public cache API or language-service workaround. Storage declarations inside an
extension remain invalid; this change does not add extension backing fields.


### Source/import identity during declarations

Import binding resolves an indexed source type in the requested namespace before
metadata fallback when declaration completion is suppressed. It also retains
already-resolved source-owned symbols instead of canonicalizing them through a
metadata lookup that deliberately excludes incomplete source declarations. This
keeps member signatures bound to the source definition when a referenced assembly
contains a type with the same metadata name. Metadata-only candidates retain the
existing target/assembly selection rules. Regression coverage checks semantic and
emitted identity in both file orders, using a source `SyntaxKind` alongside the
retained compiler assembly, plus adjacent namespace and import cases.

### Optional delegate parameters

The delegate’s `Invoke` symbol exposes `IsOptional`, `HasExplicitDefaultValue`
and `ExplicitDefaultValue` after both early discovery and full binding.
An explicit null default has `HasExplicitDefaultValue` set. A required
parameter after an optional parameter reports `RAV0317`, with the usual
exception for variadic collectors. On .NET, methods and delegates share
the same parameter flags, constant encoding and Raven option marker.

### Delegate collectors during declaration completion

Top-level and nested delegate declarations retain their collector parameter flags
and normalized collection types in `Invoke` symbols. Repeated declaration
completion reuses the delegate's existing runtime members instead of registering
duplicate `Invoke` members. Public member queries and emitted signatures therefore
observe one owned delegate signature. `ParamsMetadataTests` covers both declaration
paths together with their exported array-collector metadata.

Collector validation examines the underlying collection type without discarding
the parameter's nullable annotation. Nullable arrays and collection interfaces
retain `IsVarParams`; normal-form null arguments remain null, while expanded and
omitted arguments construct collections. CLI array-collector metadata likewise
recognizes an array under a nullable annotation.

### Null-coalescing assignment

`??=` uses ordinary writable-location validation and assignment conversions,
then binds a guarded mutation with a null pattern. It preserves assignment's
`unit` type. The guard does not bind overloaded equality, and mutation-location
capture evaluates reference receivers and indices once. User RHS expressions
remain inside the guarded write, including property and indexer setters.
Conditional receiver assignments retain their outer receiver-null guard.

On .NET, a reference-constrained `T?` occupies the same generic slot as `T`.
The emitter boxes the slot for the null test used by both `is null` and
`??=`. A value-constrained `T?` still uses `Nullable<T>.HasValue`.

An unconstrained `T?` also shares storage with `T`. A declaration pattern
that narrows this input to `T` must test for null before assigning the
capture. An exact `T` payload capture preserves a present null in a union.

The emitter produces a `unit` value when a statement-only block is consumed as an
expression, including nested guarded mutation blocks. Runtime regressions cover
nullable reference/value locals, static fields, ref storage, arrays, properties,
indexers, conditional receivers, overloaded equality, and rejected storage/value
combinations. These are .NET execution checks, not native runtime qualification.

## Ref-like result lifetime analysis

Ref-safety analysis visits expression children before recording their result's
lifetime. This includes compiler-created receiver captures in range slicing.
Result blocks retain their final expression's origin; ref-like invocation results
can retain the receiver and unscoped arguments. Stack allocations, local references
and scoped values therefore remain restricted through slices and aliases.
Writes through `ref`/`out` storage distinguish ordinary value copies from
ref-like lifetime escapes. Reading an ordinary value from a scoped reference
(including an implicitly scoped `out` parameter) does not make that value scoped;
copying it to another destination does not report a scoped-escape diagnostic.
The analysis remains shared by .NET and neoCLR; runtime validation is reported
separately from target-independent diagnostic tests.
Non-ref-like call results do not inherit these lifetime restrictions. The runtime
contract selects slice members; shared flow analysis owns escape diagnostics.

Output-discard arguments (`out _`) have no input type during overload resolution.
They neither infer method type parameters nor favor a candidate's output type.
After selection, binding supplies a distinct hidden storage location of each
output parameter's element type. No source local named `_` is introduced.

Field declaration rebinding completes the initializer on the existing canonical
field symbol when its declared type is unchanged. Earlier references retain that
identity, while emission observes the fully bound initializer rather than a
provisional recovery expression from before all member signatures were available.
Unresolved initializers still contribute diagnostics and prevent successful emit.


### Local-function receiver captures

`GetCapturedVariables` includes the enclosing type symbol for a local function
that accesses the enclosing instance through `self` or an unqualified instance
member. Binding records an explicit receiver for those accesses so shared
capture analysis and target backends receive the same dependency. An explicitly
static function or a static containing method prevents enclosing-instance capture.

### Target-typed null suppression

A suppressed null literal uses the reference target supplied by its enclosing
return, initializer, assignment, or invocation. Cold `GetTypeInfo` queries bind
that context before using targetless argument pre-inference state; type and
operation queries must agree with diagnostics-first binding. Suppression changes
the reference's static type without adding a runtime null check. This is shared
language behavior; CLI execution tests validate the .NET implementation.

### Member lookup signatures

Member lookup compares method arity, parameter types and passing modes
before overload resolution. A value parameter and a by-reference parameter
remain distinct regardless of declaration order. Inherited generic methods
are compared in a common type parameter scope, so spelling a parameter
`T` or `U` does not create an extra candidate. When only the return type
differs, lookup keeps the most-derived declaration.

### Callable overload result comparison

Synchronous lambda overload ranking compares result conversions when candidate
callable input signatures agree. A provisional delegate attached during earlier
candidate binding does not act as the lambda's natural type for this comparison.
The shared path handles .NET delegates, expression-tree delegates, and neoCLR
structural callables; async-specific ranking remains separate.

Argument binding infers each generic overload's callback inputs from ordinary
arguments before binding the callback body, reusing each argument's natural
binding within the pre-inference pass. A type-qualified static extension call
has no implicit receiver argument. These choices belong to compiler binding, so
semantic-model queries and one-shot compilation use the same selected signature.

Same-signature class methods are ranked by their declaring-type inheritance
when argument conversions are otherwise tied: a derived declaration takes
precedence over its inherited counterpart, including different result types.
Inherited methods with different parameter signatures remain available.

Invocation result projection removes annotation-only nullable decoration from
known value types when the return contract uses the underlying value ABI. Method
symbols retain their declared annotation. Genuine nullable-value storage and
nullable reference returns remain nullable; this distinguishes unconstrained
generic `T?` annotations substituted with a struct from actual `Nullable<T>`.

Reference-conversion classification follows a type parameter's class constraints,
including chains through other type parameters, to the effective class and its
reference-convertible bases/interfaces. Constraint traversal is cycle-protected.
Unrelated class conversions are not introduced by these constraints.

Tuple expression binding infers element names from identifiers and member access,
then removes duplicate or reserved inferred names before creating tuple symbols.
GetTypeInfo and tuple member lookup expose those names on cold and warm queries;
explicitly annotated target tuples keep their declared names. The same binding
path creates .NET tuple projections and neoCLR structural tuple elements.

### Attribute constructors and named assignments

The attribute binder tracks positional arguments separately from named
entries. A writable instance property or instance field matched by name
contributes to `AttributeData.NamedArguments` and stays out of constructor
overload resolution. Other named entries can still name constructor parameters.

When constructor overloads disagree about a positional parameter type, the
binder can still resolve an enum member such as `.Friday` if the enum
candidates agree on one enum type. The semantic model exposes the selected
constructor through `GetSymbolInfo` regardless of whether diagnostics ran first.

### Array-valued attribute constants

Source attributes expose array arguments as `TypedConstantKind.Array`, preserving
ordered `Values` for empty, short and larger arrays, including expanded `params`
arguments. Binding does not require the array length to match an internal builder
capacity. Cold symbol queries and diagnostic-first queries follow the same path;
metadata emission consumes the resulting constants. This is shared attribute
binding before target-specific metadata encoding.

### Conversion policy belongs to the compilation

Use `compilation.ClassifyConversion(source, destination)` to classify a pair
of types under that compilation’s options and runtime contract. The optional
`includeUserDefined` argument defaults to `true`. Passing `false` excludes
user-defined operators without affecting later queries that allow them.
Array covariance and grapheme character handling follow the compilation
options. The runtime contract supplies function return type projection
and the name of the erased value carrier where supported.

Two compilations can give different answers for the same pair of symbols.
Keep conversion results scoped to the compilation. During binding, checked
operator selection is a separate query and cannot replace an ordinary
conversion result.

### Explicit nullable reference conversions

`ClassifyConversion` recognizes ordinary reference casts from a nullable source
through its underlying reference relationship. Annotation narrowing to a
nonnullable reference is an explicit reference conversion, including an underlying
identity/upcast; it is not an implicit or identity conversion. `GetTypeInfo` and
conversion operations retain the written cast target. CLI emission already
projects reference annotations to their underlying type, preserving null and
object identity and throwing `InvalidCastException` for an incompatible runtime
object. Nullable value, unboxing and user-defined conversion rules are unchanged.

### Unrelated interface reference conversions

`ClassifyConversion` reports an explicit reference conversion between unrelated
interfaces. Property-pattern compatibility uses this same conversion fact, so a
value statically typed as one interface may be tested against another interface's
members. No implicit conversion is introduced. This shared classifier applies to
.NET and neoCLR; .NET runtime coverage does not establish native neoCLR execution.

### Local functions in default interface bodies

CLI emission recognizes block-bodied and expression-bodied local functions when
choosing interface method flags and emitting bodies. These internal helpers retain
their executable bodies and do not become abstract virtual interface contracts.
C# consumers need only implement the interface's declared abstract members. This
is a shared CLI-emitter correction; native neoCLR code generation is not validated
by the modern .NET runtime tests.

### Inherited method signatures

Method hiding and override lookup request the matching base signature
across partial declarations. They compare generic arity and substitute
the derived method’s type parameters by position before comparing parameter
types and passing modes. Hiding checks accessibility and ignores return
type. Overrides also check return compatibility and retain the original
base method as the overridden symbol. Explicit interface implementations
are excluded from class method candidates.

### Preliminary property and event contracts

Source property accessor signatures retain declared abstract, virtual, override
and final modifiers before full property binding. Bodyless interface properties
also expose abstract accessors at this stage. These facts must be available during
reentrant binding; a later completion cannot undo an incorrect override diagnostic
already produced by a derived declaration.

Property override lookup admits the requested base member signature across partial
declarations before enumerating candidates, retaining constructed generic base
substitution. Cold `GetDeclaredSymbol` and diagnostics-first queries follow the
same rules. Modifier validation, override association and body binding remain owned
by the full member binder. This is shared language binding before target-specific
encoding. .NET remains the default.

For a getter-only property or indexer, the override may narrow the reference
return type under the same runtime capability as a covariant method.
The derived property reports its declared type and its getter overrides
the inherited getter. A setter or initializer on either side keeps the
property type invariant. Member hiding and indexer parameter matching
continue to use the original signature comparison.

Both compiler sources preserve explicit accessor accessibility, async
getters and the distinction between `init` and `set`. For example,
`val Status: int { private set; }` exposes its implicit getter and private
setter before the property body is bound. Shorthand interface properties
expose abstract accessors. Default interface implementations retain their
virtual dispatch semantics.

Preliminary event accessors carry the event’s inheritance modifiers.
Full binding completes the matching source event and its accessors in place.
Partial, extension and explicit interface events require the full binder.

Both parts of a partial event resolve to the same event symbol. Each accessor
owns its implicit `value` parameter and lists its implementation syntax first,
regardless of syntax tree order. A partial definition contributes no backing
field. Event hiding checks ignore inaccessible inherited events. An invalid
override reports its override diagnostic without a second hiding warning.

A method group converted to a nullable delegate uses the underlying delegate
for overload selection and delegate creation. This preserves the declared
handler type on both add and remove. Inside the declaring type, an ordinary
read of a field-like event binds to its backing storage. Subscription still
uses the event accessors. A custom event has no readable delegate value.

Preliminary named-type lookup checks enclosing namespaces after the current
scope and its effective imports, without jumping from the current scope directly
to global types. This includes implicit namespace levels in dotted declarations.
A same-named type farther out must not leave a nearer property signature as an
error type or produce an erroneous missing-override diagnostic. Regressions cover
one-file and multi-file declaration order, cold queries and diagnostics-first
queries on .NET and the neoCLR semantic target using CLI metadata references;
they do not establish native runtime execution.

### Init-only property assignment contexts

Property assignment binding checks the receiver and the innermost callable.
Constructors and init accessors may invoke accessible init setters on their
implicit receiver, self or base, including inherited generic properties. Initializer
blocks use the constructor context. Another instance, ordinary methods, lambdas
and local functions retain read-only diagnostics. Init setters participate in
ordinary assignment, compound updates and increments in the permitted context,
so computed setters retain observable behavior rather than being replaced by
backing-field writes. Imported CLI init setters follow the same binding rule.

This policy is shared before .NET/neoCLR lowering. The binder has not yet been
translated to Raven; its future translation must preserve this receiver-sensitive
contract. The pending ParseOptions translation retains its direct init-property
constructor assignments and benefits from the C# bootstrap correction.

Imported setters carrying the CLI `IsExternalInit` required return modifier expose
`MethodKind.InitOnly`. Ordinary setters expose `PropertySet`. Metadata import must
retain this distinction so assignment, compound updates, increments and pipeline
writes use the same construction/receiver checks as source init properties.

### Static constructor synthesis

A type with initialized static fields exposes one static constructor
through `GetMembers()`. The class declaration binder checks existing
constructor symbols and all source parts before synthesizing one. This
preserves the declared constructor even when its part is bound after
a field initializer. Static constructors do not suppress a default
instance constructor.

### Implicit metadata value construction

Parameterless metadata value construction binds to a canonical synthesized
constructor when no instance parameterless constructor was declared. Constructor
symbols, type information and object-creation operations retain normal construction
shape; lowering chooses value initialization. Constructed metadata member
projections retain reference identity across named and all-member queries, while
mutable declaration states continue through their existing refresh path.

### Common interface inference

Nominal inference includes an interface operand itself when testing shared
contracts, retains a unique most-specific common interface and preserves generic
arguments. Arrays participate through their semantic base type and implemented
interfaces, so `IEnumerable<T>? ?? T[]` retains `IEnumerable<T>` rather than
falling back to `object`. Every operand constrains inference; an array is never
silently removed from the comparison. Incomparable surviving interfaces use the
class/object fallback.
Reference `if` branches consult the same nominal inference when ordinary operand
conversion does not determine a more specific result. Existing valid interface
operand conversions retain their inferred type, including variance conversions.

Cold type/symbol queries and queries after diagnostics expose the same typed
contract. Runtime reference identity and coalescing short-circuit behavior are
preserved. The shared normalization and binder components have not yet been ported;
the pending Raven syntax-tree implementation benefits through its C# bootstrap.

### Same-named values and types for static data

Member binding recognizes a simple receiver name whose value and type meanings
have the same type when accessing a static field or property, including enum
constants. It binds a type receiver without evaluating the value or requiring a
property getter. Constant parameter defaults use that same binder path. Member
and receiver symbol queries retain the static member and named type respectively,
before or after diagnostics. A cold receiver query with competing type/value
meanings binds the containing member access before publishing a symbol; it must
not publish an available type name as the answer for a differently typed property.
Qualified value receivers and differently typed shadows retain ordinary lookup. This does not broaden method-overload resolution.
The shared binder has not yet been ported; the C# bootstrap correction enables
Raven ParseOptions and CompilationOptions without qualifying static data accesses.

### Variance-aware generic inference

Overload inference retains lower, upper and exact bounds per candidate instead
of destructively widening one substitution. Declared generic variance determines
the bound direction, including nested contravariance. Candidate fixing preserves
all nominal constraints. For the selected reference type, exact annotation bounds
take precedence over lower annotation bounds; upper-only annotations admit null
only when all matching upper bounds do. Method-group trials copy their evidence
and preserve already established ordinary-argument substitutions. Contextual
callback hints containing the inference variable itself supply no new bound.

The source and imported symbol contracts drive this shared algorithm; no target
name checks or metadata-specific comparer exceptions are used. The inference
component has not yet been translated, so the C# bootstrap correction enables
the unchanged Raven source.

Cold symbol queries inside callbacks resolve the enclosing executable context
before accepting a provisional overload failure. Rebind-root selection stops at
function and method declarations: an arrow-body query binds the body expression,
not a declaration that merely registers a signature. The existing re-entry guard
protects contextual binding. Repeated queries and diagnostics-first queries agree.

### Accessibility in method and field hiding diagnostics

Type-member binding checks accessibility from the declaring type when searching
base methods and fields for hiding candidates. Inaccessible members are skipped
while lookup continues through the base hierarchy. This uses shared symbol
accessibility, so both target frontends retain the same foundational rule. It
does not alter emitted members, runtime dispatch or explicit override validation.
Generated Raven syntax-node caches can keep their existing private field names.

### Abstract properties have no backing storage

An abstract property is not classified as an auto-property and has no synthesized
backing field. This holds for explicit accessor lists and shorthand declarations,
before and after diagnostics. Accessor symbols remain abstract. CLI metadata
contains the abstract accessors without a storage field, and the uninitialized
property analyzer therefore has no stored value to check. The shared binder owns
this distinction for both targets; native storage/code-generation remains target
owned. This binder has not yet been translated, so the bootstrap fix enables the
unchanged generated Raven abstract syntax-node contracts.

### Explicit extension attributes retain lexical access

Methods marked with ExtensionAttribute in ordinary static classes use their
method/container as the accessibility context. They can invoke private helpers
in that container while receiver-private members remain inaccessible. Raven
extension declarations retain their existing assembly-level access context.
The distinction is based on declaration ownership, not the target name.

### Syntax reflection list membership

`SyntaxNodeReflectionExtensions.GetPropertyNameForListItem` recognizes generated
concrete `SyntaxList<TNode>` and `SeparatedSyntaxList<TNode>` properties through
their covariant node enumeration. Token lookup checks immediate child tokens and
separated-list separators. A `SyntaxTokenList` matches only when it contains the
requested token; an unrelated token returns no property name.

### Conditional nullability metadata

Imported `NotNullIfNotNull` attributes are available as metadata, but invocation
results retain their declared nullable types. This follows Raven's deliberate
absence of C#-style nullable flow state (see `docs/lang/feature-meaning.md`).
A known non-null result must be pattern-bound or explicitly unwrapped. The port
therefore unwraps the path helper results for known non-null inputs; this is an
adaptation to existing Raven semantics, not a missing flow-analysis fix.

### Grouped pattern syntax and operations

`ParenthesizedPatternSyntax` preserves grouping tokens and its inner `Pattern`.
It binds to the inner pattern without introducing a deconstruction operation.
Operation queries on the wrapper expose the inner pattern operation and retain
its children, including nested alternatives under `not`. An explicit singleton
positional pattern, `(pattern,)`, retains `PositionalPatternSyntax`; analyzer
fixes must preserve its distinguishing comma. Grouping applies to shared syntax
and binding, independently of runtime target.

### Out assignments in local initializers

The method-body out-parameter analysis visits local declarator initializers in
execution order. A normally completing initializer that forwards an `out`
parameter establishes assignment for subsequent statements and normal exits.
Calls on conditional short-circuit paths do not establish guaranteed assignment.
This is shared binder behavior for .NET and neoCLR; runtime regression validation
for this correction executes on modern .NET.

### Parser context last-token delegation

A parser context with a valid parent delegates LastToken even when the parent's
value is null. No consumed token is a valid initial state; only a missing parent
on the delegating base implementation raises the missing-context exception.
The C# bootstrap and Raven parser contexts use the same rule, keeping initial
terminator checks safe for EOF, closing braces and following statement keywords.
This is shared parser behavior, independent of target runtime policy.

### Conditional values at block-expression tails

A final non-semicolon-terminated if/if-let with an else in a BlockSyntax is
parsed in expression context, including its branch blocks. The parser restores
the initial checkpoint and diagnostics before parsing that final conditional
as an expression. Type queries therefore expose the conditional result rather
than a discarded statement value. Non-final conditionals and explicit semicolon
terminators preserve statement syntax. This is target-independent parsing;
compile-and-execute regressions currently exercise modern .NET.

### Constructor-constraint recovery

An incomplete `new(` constraint produces a constructor-constraint syntax node
with a missing closing-parenthesis token. Its character-expected diagnostic
identifies `)`, rather than an unrelated operator. Constraint parsing and
recovery are shared by targets; runtime-specific admissibility remains owned
by the target contracts.


### Abrupt match arms and contextual result types

A match arm that unconditionally transfers control (for example, a block whose
branches explicitly return) does not supply a match result. Binding retains its
control transfer and excludes it from result conversion, including a statement-form
match in the implicit-return position of a function. Ordinary value-producing arms
still receive and must satisfy their contextual result type. This is shared binder
behavior for .NET and neoCLR, not a target-specific conversion policy.

Property-pattern member paths use shared instance-member lookup, including base
classes and inherited interfaces. Source member signatures are completed through
the same binder-owned lookup path used for ordinary member access. This applies
to both source and metadata symbols and is independent of the runtime target.


### Out assignments in conditional tests

The method-body analyzer evaluates an `if` condition before analyzing its
branches. A direct `out` call, including one under unary negation or in the
always-evaluated left operand of a short-circuit expression, establishes
assignment for both branches and subsequent normal exits. A call confined to
the right operand of `&&` or `||` does not establish unconditional assignment.
The rule is shared by .NET and neoCLR binding; no runtime-specific encoding is
involved.


### Expanded macro documents

`GetExpandedRoot()` returns the formatted expansion of a compilation unit.
`GetExpandedDeclaration(attribute)` returns the sections produced for a
declaration in source order. Introduced members precede the rewritten
declaration and peers follow it. An explicit empty member expansion removes
the invocation.

Both queries check the files observed by freestanding macros before reusing
cached syntax. A change to a dependency invalidates the expanded root and
declaration sections on that semantic model. Either query can run first.

Each semantic model creates its attached and freestanding expansion caches
independently on first use. Checking a model for stale expansions or observed
paths before any freestanding invocation leaves that cache uninitialized.
A later expansion can still add dependencies. Diagnostics and emission must
continue checking them, even on an otherwise unchanged source snapshot.

### Statement ranges and data flow

`AnalyzeDataFlow(firstStatement, lastStatement)` accepts an inclusive range
in a statement block or block expression. Reversed ranges and endpoints
in different blocks produce an unsuccessful analysis. For straight-line
local declarations, initialized locals from earlier statements contribute
to `DefinitelyAssignedOnEntry`. The exit set retains those assignments and
includes locals initialized in the selected statements. Initializer reads
and declarations belong to the selected range only.

The walker is syntax based. Its assignment sets do not establish full
path-sensitive definite assignment across loops or exceptional exits.

### Statement ranges and control flow

`AnalyzeControlFlow(firstStatement, lastStatement)` selects an inclusive
range in one statement block or block expression. Earlier statements in
that block determine whether execution can reach the start of the range.
Returns and unreachable statements outside the range are excluded.
Statements after the last selected statement cannot change
`EndPointIsReachable`. A reversed range or endpoints in different blocks
produce an unsuccessful analysis.

A reachable forward `goto` resumes flow at its target label. Intervening
statements remain unreachable unless another path reaches them. A jump
after an unconditional return cannot make its target reachable. Range
analysis uses the same rule for jumps in the preceding statements.

### Local function declarations and control flow

`AnalyzeControlFlow` does not treat a local function declaration as an executable
statement in its enclosing body. A declaration after a return or non-completing
loop neither restores reachability nor appears in `UnreachableStatements`.
Consequently it does not produce an enclosing unreachable-code warning. The
local function body retains its own control-flow analysis and diagnostics.
This is shared .NET/neoCLR compiler behavior; no target encoding changes.


### Delegate parameter discovery

Namespace and nested delegates use the same signature binder. Querying the
delegate before diagnostics preserves its constructor and `Invoke` method.
An untyped parameter retains its position with `TypeKind.Error` and reports
`RAV0921`. The `IsMutable` flag is set for `ref` and `out` parameters.
A `scoped` value parameter must have a ref-like type even when a query
has already created the signature.

### Missing operator parameter types

`GetDeclaredSymbol` preserves an operator or conversion method and its
parameter positions when a type annotation is missing. The affected
parameter has `TypeKind.Error`. Diagnostic `RAV0921` points to its name.
Checked declarations and instance compound operators use the same recovery.

### Missing indexer parameter types

Preliminary declaration flags a missing indexer parameter type annotation.
Full binding uses the error type for that parameter. This also applies to
extension indexers with expression bodies or explicit accessors.
`SemanticModel.GetDiagnostics()` reports the missing type once at the parameter
name and independently flags a disallowed binding keyword at its own span.

### Duplicate generic methods

Duplicate detection compares methods of the same generic arity using the
current declaration’s type parameters in both signatures. Renaming a type
parameter preserves its position, including inside arrays and constructed
types. Using a different position can distinguish overloads. For example,
`Read<T, U>(value: T)` and `Read<A, B>(value: B)` remain distinct.

For conflicting source methods, `RAV0111` identifies the later declaration.
Within one file this follows source position. Across partial declarations
it follows the compilation’s syntax tree order, independent of file names
and which declaration was queried first.

### Operator pairs across partial declarations

The binder checks an operator’s counterpart in the scope of the part that
declares it. It resolves the parameter and return types from syntax without
binding the sibling method body. A matching ordinary operator or conversion
satisfies a checked declaration even when the files use different aliases.
An alias resolving to a different type cannot satisfy the pair. Truth
operators use the same scope rule for the partner’s operand.

### Indexer declaration identity

For overloaded indexers, `GetDeclaredSymbol` distinguishes declarations by
syntax tree and span. Querying the getter or setter first returns the same
method instance as the owning indexer’s `GetMethod` or `SetMethod`.
Requesting diagnostics before or after lookup preserves that identity.

### Explicit interface implementation symbols

The binder resolves the named interface member across syntax trees before
comparing signatures. It substitutes the implementing method’s type parameters
by position for comparison. `ExplicitInterfaceImplementations` retains the
original slot on the requested interface, including its own method type
parameters. An incompatible member with the same name does not create a link.

Source explicit-interface indexers record `ExplicitInterfaceImplementations` on
the property symbol as well as each implemented accessor. An expression-bodied
indexer records its getter's interface method link just as an accessor-list
indexer does. Conformance checks and emitted interface dispatch use those links;
qualified metadata names alone do not establish implementation. This symbol
contract is shared across targets; runtime regression coverage executes on .NET.

Both indexer getter forms check the same inherited or explicit interface
parameter contracts. Removing `scoped` reports `RAV0358` at the parameter
identifier. The expression-bodied getter keeps the indexer as its declaring
syntax and the arrow clause as the key for its body binder.

Local function symbol identity includes declaration identity in addition to its
signature. Two same-named, same-signature functions in different methods are
distinct symbols, including when neither captures state. Equality and hashing
use the same declaration identity; emission caches must not merge their bodies
or capture frames.

The same definite-assignment rule applies to `while` conditions: the condition
runs before the first body execution and before normal condition-false exit.
An unconditional forwarded `out` call in the condition establishes assignment
in both places; a call reachable only through a short-circuit operand does not.
Assignments made only in the loop body are not assumed to occur.

Output declarations initialize their new local on the declaring call, including
readonly `let`/`val` bindings. Later writable by-reference uses retain ordinary
mutability checks. During overload resolution, an output declaration with no
known type is a binding-only placeholder, not an error or an input inference
source. The selected output parameter supplies the concrete local type before
conversion/lowering. Rebinding replaces the preliminary local in declaration
state and the identifier cache; placeholders must not reach emission.


Syntax-port stabilization preserves ordinary lexical lookup: nested types may
refer to accessible enclosing static members, nearest type members take priority,
and a local-function parameter shadows a later declaration in its enclosing
block. Lambda return inference also examines type parameters nested inside named,
array, nullable and reference return shapes, while retaining already-bound lexical
type parameters. These are shared binder contracts, not .NET-only syntax rules.


Ordinary call arguments may infer a method type parameter to the enclosing
method's same type parameter, including through constructed types, arrays, tuples
and params elements. Recursive generic calls therefore do not require redundant
explicit type arguments. Unfixed contextual callback placeholders remain excluded
from inference evidence; this distinction is owned by shared overload resolution.

### Escaped backing-field names

Binding, property-storage classification and semantic symbol projection recognize
only the unescaped `field` spelling as the backing-field keyword. Escaped names
resolve through ordinary scope lookup. Cold symbol queries and diagnostics-first
queries agree and do not introduce storage for an escaped local inside an accessor.
This source-level behavior is shared by .NET and neoCLR.

### Conversion result values

`Conversion` is a readonly value type with explicit generic value equality.
Equality, hashing and operators retain all conversion flags and compare method
and constructor symbols through `SymbolEqualityComparer.Default`. This custom
symbol-aware behavior is preserved rather than replaced by default member equality.
`default(Conversion)`, the parameterless constructor and `Conversion.None` represent
absence: `Exists`, `IsImplicit` and `IsExplicit` are all false. An existing explicit
conversion has `Exists == true` and `IsImplicit == false`. `WithAlias` preserves
absence and all other facts, and never removes an existing alias marker. These are
shared result-value contracts, independent of the selected target.

Conversion hashing handles optional symbols explicitly: a missing symbol contributes
zero; a present symbol contributes its semantic hash. This preserves the former
`HashCode.Add(value, comparer)` behavior while keeping nullable arguments out of
contravariant comparer conversions. Raven deliberately preserves the direction of
nullable reference variance: a non-null-consuming comparer is not a promise to
accept nullable values. This local implementation choice does not relax that rule.

### Cached conditional pattern scope

When a conditional expression is rebound with a contextual argument type, its
cached condition may already contain the declared pattern symbols. The binder
re-registers those same symbols for successful-branch lookup before binding nested
calls, then restores the prior scope before entering the else branch. Cached bound
nodes do not imply that temporary local registrations are still active. Cold
symbol queries, diagnostics-first queries and repeated type/symbol queries use the
same declared locals. Successful-branch identifier queries for ordinary `if`
expressions resolve through the existing pattern-declaration binding path, just
as `if let` expressions do; they must not return a temporary inferred local.
The correction is shared by both target configurations;
modern .NET runtime tests establish execution only for that target. No syntax or
public semantic-query API is added.

### Guard captures and cached value queries

A guarded declaration introduces its pattern locals after the failure branch.
Binding the failed-match branch restores the enclosing lookup state; it must not
expose the uninitialized captures. Existing fields remain available there.
Diagnostics-first and cold symbol queries preserve this distinction regardless
of which branch is queried first.

For value identifiers, `GetSymbolInfo` reuses cached local/parameter symbol
mappings or valid bound values before contextual method-group discovery. This
avoids repeating imported method lookup for guard captures. The optimization
retains canonical declaration identity and adds no public cache API. This is
shared target-independent binding behavior; target-configured tests do not imply
native neoCLR execution. The binder and semantic model are not yet translated
into Raven, so the port uses this corrected C# implementation.

### Symbol result value contract

`SymbolInfo` is a readonly record struct. Typed equality, object equality and the
`==`/`!=` operators compare its symbol, candidate reason and candidate-array value.
Candidate arrays retain `ImmutableArray` storage equality; this change does not
introduce sequence comparison or change symbol equality. `default(SymbolInfo)`
retains a default candidate array, whereas `SymbolInfo.None` has an empty array.
Both display as `None`, but their stored values remain distinct. Existing internal
constructors, success classification and custom display text are preserved.

The bound-expression helper preserves error candidates independently of successful
symbol selection. Method-group results retain `CandidateReason.MemberGroup`;
delegate creation retains the same candidate sequence but reports the selected
method with `CandidateReason.None` on success. On failure both expose the mapped
binding reason without publishing a successful symbol. Empty error candidate sets
fall back to a known symbol when available. These rules are shared by the C# and
Raven implementations; they do not depend on target runtime representation.

### Imported override chains in unqualified lookup

Unqualified method lookup selects the most-derived override even when the
inheritance chain includes imported overrides without source override links.
For example, a struct's `ToString()` override excludes both the inherited
`System.ValueType` and `System.Object` slots. Virtual signatures are compared in
the overriding method's generic context; distinct parameter signatures and
ref-kinds remain overload candidates. Return types do not distinguish a virtual
slot. This lookup rule is shared by .NET and neoCLR semantic binding.

The single-symbol constructor uses an explicit non-null pattern binding before
creating its candidate array in both C# and Raven. This preserves behavior while
respecting Raven's documented static nullability: a plain null check does not
change the original variable's type. See [nullability](../../lang/nullability.md).
This translation does not enable compatibility narrowing or relax nullable generic
argument rules.

### Type result value contract

`TypeInfo` remains a reference type and is now a record class. Results compare
their stored `Type`, `ConvertedType` and `Conversion` values instead of object
identity, and support typed equality and record operators. Symbol fields retain
their symbol equality contract; conversion classification uses `Conversion`'s
custom value equality. The existing internal constructor and get-only properties
are unchanged. Record display now exposes the stored result fields.

### Non-reporting scope lifetime

`DiagnosticBag.CreateNonReportingScope()` returns an idempotent disposable. Only
the first disposal releases that scope's reporting suppression, including when
multiple threads dispose the same scope concurrently. Other active scopes continue
to suppress reporting, and later scopes remain effective. The disposable atomically
releases its bag reference; reporting and diagnostic deduplication retain their
existing concurrent behavior.

### Constant argument conversions

Argument binding and overload selection use the bound expression's constant value
when checking implicit integer constant conversions. An in-range `int` constant
can satisfy a `byte` parameter, including constructor and expanded `params`
arguments. Nonconstant `int` values still require an explicit conversion.
The expression keeps its primitive semantic type; constant evaluation does not
change public symbol types into literal types. The type-only
`Compilation.ClassifyConversion` API has no expression value and therefore does
not establish whether a particular integer expression fits a smaller type.
This binding behavior is shared by .NET and neoCLR.

Nullable `params` container annotations are removed when finding the element type
for overload applicability and generic inference, matching argument binding.
Element nullability is preserved. A null array in normal form remains distinct
from an expanded array containing a nullable element. The same rule applies to
source and imported methods in both target configurations.

### Imported nullable value identity

The reflection loader recognizes constructed core `System.Nullable<T>` within
its metadata context, rather than comparing its definition to a runtime `Type`
object from another context. Imported fields, properties, method parameters and
returns, array elements and substituted generic members therefore use the same
nullable-value semantic representation as source `T?`. Equality, coalescing and
conditional access operate on that representation. The open `Nullable<>`
definition remains a named generic definition; unrelated user-defined namesakes
are not treated as the core nullable type.

Recognition uses the constructed value-type shape, definition name and the
core assembly shared with its `ValueType` base. This metadata correction does not
relax source nullable-value declaration policy. Imported and inferred nullable
values remain distinct from explicitly declaring a disallowed nullable value.
Coverage includes both targets' semantic paths with CLI references and .NET 11
runtime execution; native neoCLR execution is not claimed.

### Conditional extension receiver emission

An extension invocation may move its receiver into argument zero during lowering.
Conditional-access emission must still evaluate the complete intermediate member
or method chain before supplying that argument. For `value?.Number.IsPositive()`,
the extension receives `Number`, not `value`. A null root skips the chain; a
non-null root evaluates intermediate getters and calls exactly once. The CLI
emitter owns this correction; the emitter has not yet been ported to Raven.
Validation includes imported extensions, property/method receivers and .NET 11
execution. Native neoCLR execution is not established by this validation.

### Lexical type names in constructor expressions

Expression symbol lookup follows the same lexical type scopes as type annotations.
An unqualified `Token()` inside `Outer.Inner.Token` constructs that type even if
an unrelated global `Token` exists. Enclosing namespace types remain visible from
dotted namespace declarations. Local namespace declarations precede imported type
families, while aliases and local callable values retain their existing precedence.
Generic construction with explicit type parameters retains its selected type.
Same-scope constructor arity alternatives remain available.

The owning block, namespace and import binders provide these lookup facts; callers
do not rewrite constructor names or bypass semantic queries. This is shared binding
for .NET and neoCLR. Semantic checks using CLI metadata do not establish native
neoCLR execution.

### Auto-property storage mutability

The shared property binder exposes get-only and init-only auto-property backing
fields as readonly. Explicit `set` accessors retain mutable storage. This applies
to classes, structs and static properties, independent of the runtime target.
Implicit stored declarations continue to follow their `val`/`var` mutability;
accessor bodies using contextual `field` retain mutable storage, since a getter
body can update that field without a setter.

CLI emission uses `initonly` for these readonly fields. Constructor assignments,
initializers and init accessors retain their initialization behavior. The symbol
policy is shared with neoCLR; its native backend must honor the same storage
facts. Comparison tests use C# metadata and .NET execution, with separate .NET and
neoCLR semantic checks using CLI references. No native execution is claimed.
The property binder has not yet been ported to Raven; its translation must retain
this policy. The translated result objects rely on these readonly storage facts.

### Open classes and interface conversions

`Compilation.ClassifyConversion` recognizes explicit reference conversions between
an open class and an interface in either direction, including abstract classes
that do not themselves implement the interface. Closed classes still require an
implementation. Type-pattern compatibility uses this reference-conversion fact
without admitting user-defined conversions. This shared binding rule also applies
to neoCLR; host-reference semantic tests do not establish native execution.

### Named collector argument mapping

Overload resolution considers normal and expanded forms for a named collector
argument, just as for one positional argument. The shared argument map retains
the candidate collector argument until conversion classification chooses the
collection or its element type. Generic collector inference tries normal form
with provisional bounds and retains them only when the supplied argument converts
to the inferred collection type. Otherwise, expanded-form inference starts from
the original bounds and infers from the element. A scalar cannot suppress element
inference merely because the normal-form inference walk found no contradiction.
Collection expressions infer from their elements rather than from their provisional
natural collection type. Array and nullable wrappers participate in substitution.
Repeated collector names, including repeated named spreads, reject the candidate.
This rule is shared by .NET and neoCLR binding; runtime regressions execute on
modern .NET, while neoCLR checks use host references for semantic queries only.

### Generic storage type identity and constraint diagnostics

A resolved constructed type retains its identity when a type argument violates a
constraint. Property symbols expose that type and its arguments before and after
diagnostics, matching C#; constraint violations remain errors rather than replacing
the resolved signature with an error type. Unresolved types and invalid storage
shapes still follow their existing error handling.

This separation also prevents an early declaration-time constraint check from
permanently poisoning a property signature while another source file's inheritance
is still being bound. Tests cover all source-file permutations, valid and invalid
constraints, stable public symbol queries, and observable update behavior.
The binder is shared by .NET and neoCLR. Runtime validation here covers
modern .NET. The neoCLR checks cover binding with host references only.

### Nullable extension receivers

For a qualified extension call, the shared binder checks the selected method’s
receiver parameter before reporting `RAV0402`. A nullable argument can flow
straight to a nullable receiver parameter. `GetSymbolInfo` exposes the selected
extension and its receiver type. The target contract continues to determine
which instance members the runtime provides on a nullable wrapper.

Qualified `nameof` operands resolve local and parameter receivers in lexical
scope before namespace/type fallback. Constructor initializer arguments have
an owning initializer binder, including queries made before diagnostics; later
queries reuse that scope. The operand remains compile-time-only and is not
executed. This behavior is shared by the compiler targets.

Partial nominal types complete a base header supplied by another part before
validating overrides against a still-default `object` base. Header lookup uses
the declaring part's imports and preserves its binder-owned state. Emission-first
and semantic-query-first declaration orders must agree; completed headers are
not rebound merely because another partial part is visited.

Repeated primary-constructor declaration passes retain the constructor symbol
already published on the type. Initializer binding completes that symbol rather
than a duplicate discarded by member deduplication, keeping emitted base calls
consistent with semantic binding.

## Constructed field-only properties

Binding private stored properties through constructed or nested types resolves
the original property's storage policy, then projects its backing field onto the
constructed containing type. Reads and writes therefore retain substituted field
types rather than attempting a getter/setter call for storage that emits only a
field. Constructor-only write checks remain in force. This is shared binding
behavior; the correction is validated through modern .NET emission, without a
native neoCLR execution claim. The binder has not yet been ported to Raven.

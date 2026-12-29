# Type system

Raven is statically typed. Every expression has a type, and incompatible
operations are diagnosed before the program runs.

```raven
let count = 3             // int
let name: string = "Ada"
let optional: string? = null
```

Raven uses the .NET type system directly, so existing framework and library
types can be used without wrappers. At the same time, Raven gives some CLR
shapes a consistent source-language meaning. Nullable reference and value types,
for example, are both written and analyzed as `T?` even though .NET represents
them differently in metadata.

## Never

In type position, `!` denotes a computation with no possible value. A function
declared `-> !` must never complete normally. A call to it can occupy an
expression position that expects another type. For example, an integer-returning
function can use `return Stop()` on a terminal path. Code after an unconditional
call is unreachable. Prefix negation and postfix unwrap retain their expression
meanings.

In `Result<int, !>`, constructing `Failure` would require a value of `!`.
An exhaustive match can handle just `Ok`. With `Result<!, string>` it can
handle just `Failure`. A wrapper can still have values. For example,
`Optional<!>` has `None`, so a failure carrying that optional still needs
handling.

On neoCLR the canonical type is `System.Never`. On .NET a direct method return
emits CLR `void` with `System.Diagnostics.CodeAnalysis.DoesNotReturnAttribute`
on the method. Raven recognizes this annotation on imported void methods.
A .NET generic signature carries the sealed marker `Raven.Never` from Raven.Core.
Use the matching core library when compiling these signatures.

See the [executable example](../../../samples/types/never.rav).

## Type annotations

Use type annotations where inference is insufficient or where a particular
target type is required. Locals commonly infer their type from the initializer;
function-expression parameters can infer from a delegate target; ordinary
function and method parameters still declare their parameter types explicitly:

```raven
let a = 2
let b: int = 2

func add(a: int, b: int) -> int { a + b }
```

## Type identity

Type identity follows CLR identity unless Raven defines a source-level form such
as nullable annotations, function types, or unions.

A type alias is another name for an existing type, not a new type. It therefore
participates in assignment, conversion, and overload resolution exactly as its
target does:

```raven
alias UserId = int

let id: UserId = 42
let number: int = id
```

Aliases remain transparent inside tuples and unions, so two otherwise identical
types do not become distinct merely because one spelling uses an alias.

## Built-in types

Raven provides keywords for common value types. The table below shows their
.NET mappings; runtime identities and representation come from the selected
target's core library. A mapping difference does not make the language feature
exclusive.

| Raven keyword | .NET type | Meaning |
| --- | --- | --- |
| `sbyte` | `System.SByte` | 8-bit signed integer |
| `byte` | `System.Byte` | 8-bit unsigned integer |
| `short` | `System.Int16` | 16-bit signed integer |
| `ushort` | `System.UInt16` | 16-bit unsigned integer |
| `int` | `System.Int32` | 32-bit signed integer |
| `uint` | `System.UInt32` | 32-bit unsigned integer |
| `long` | `System.Int64` | 64-bit signed integer |
| `ulong` | `System.UInt64` | 64-bit unsigned integer |
| `nint` | `System.IntPtr` | Native-sized signed integer |
| `nuint` | `System.UIntPtr` | Native-sized unsigned integer |
| `float` | `System.Single` | 32-bit floating point |
| `double` | `System.Double` | 64-bit floating point |
| `decimal` | `System.Decimal` | 128-bit decimal floating point |
| `bool` | `System.Boolean` | `true` or `false` |
| `char` | `System.Char` | UTF-16 code unit; **.NET only** keyword |
| `string` | `System.String` | UTF-16 text |
| `object` | `System.Object` | Base type of .NET reference types |
| `unit` | `System.Unit` | The single no-result value `()` |

A nonnegative constant expression of type `int` converts implicitly to
`nuint`. This includes either operand in a comparison such as `count == 0`.
A negative constant or an ordinary `int` variable requires an explicit conversion.

Other library types can be referenced by qualified name, imported name, or alias.
The neoCLR profile uses `System.Character` for grapheme character values and rejects
the `char` keyword. Its text representation is not the .NET UTF-16 contract.

`unit` is a value type and can flow through generics, tuples, and unions. It is
described in [Values, expressions, and
statements](values-and-statements.md#the-unit-value).

`null` is a literal, not a standalone type. It can flow only to nullable
locations and never satisfies a non-nullable binding or parameter.

## Literal types

Literals use their ordinary primitive types. For example, `1` is an `int`,
`"hello"` is a `string`, and `true` is a `bool`:

```raven
let one = 1
let text = "hello"
let enabled = true

let widened: double = one
```

When no target type changes the result, an inferred binding uses the literal's
standard primitive type. Literal values are not supported in type position.

See [Expressions and type inference](expressions-and-inference.md) for numeric
suffixes, target typing, and branch inference.

## Arrays

`T[]` is a one-dimensional array whose length is not part of its source type.
`T[N]` carries a fixed length:

```raven
let open: int[] = [1, 2, 3]
let fixed: int[3] = [1, 2, 3]
```

Array element types retain their generic arguments and nullability. Raven also
uses CLR multidimensional array shapes such as `T[,]` where that syntax is
accepted. Reading an element, assigning to it, and updating it with a compound
assignment all require one index per dimension. For example, use `row[i]`
for `int[]` and `matrix[i, j]` for `int[,]`. Only vectors (`T[]`) accept
from-end indices such as `^1` or stored `System.Index` values. A single range
on a vector selects a [slice](operators.md) and cannot be an assignment target.
On .NET, imported rank-one arrays displayed as `T[*]` can have a nonzero
lower bound and require an ordinary integer index.

A fixed-length `T[N]` implicitly converts to `T[]`. The reverse conversion is
not implicit. `T[N]` converts to another fixed-length `T[M]` only when `N` and
`M` are equal.

With array covariance enabled (the .NET default), a `string[]` can widen
implicitly to `object[]`. Going back requires a runtime check. For example,
`values as string[]` returns the original array if it is a `string[]` and
null if it is an `object[]`, even when every element is a string.
`(string[])values` throws on an incompatible array. Both forms require
the same rank and preserve the fixed-length rules above. Targets with
invariant arrays reject both directions between different element types.

Fixed-length inference is conservative. Raven infers or validates a length only
when a collection expression makes its element count directly available, or
when `T[](count)` supplies a compile-time constant count.
See [Collection expressions](collection-expressions.md#array-targets).

On .NET, a one-dimensional `T[]` implements `IEnumerable<T>`,
`ICollection<T>`, `IList<T>`, and their read-only counterparts. These
relationships participate in normal interface conversions. Multidimensional
arrays provide the non-generic `System.Collections.IEnumerable` relationship
instead.

## Tuple types

Tuple types describe a small group of values without requiring a named type.

Tuple types use parentheses with comma-separated element types:

```raven
let pair: (int, string) = (42, "answer")
```

Elements may optionally be named with a `name: Type` pair. Names exist only for
developer clarity and do not participate in type identity or assignment:

```raven
let tuple2: (id: int, name: string) = (no: 42, identifier: "Bar")
```

When a tuple expression is assigned to an explicitly annotated tuple type, each
element is validated against the corresponding element type. Named tuple
expressions expose both their source names and the positional `ItemN` members:

```raven
let tuple = (a: 42, b: 2)
Console.WriteLine(tuple.a)
Console.WriteLine(tuple.Item1)
```

Unlabelled identifier and member-access elements infer their final identifier as
the element name: `(left, holder.Value)` exposes `left` and `Value`. Explicit
labels take precedence. An inferred name is omitted if it duplicates another
explicit or inferred name, or matches tuple infrastructure (`CompareTo`,
`Deconstruct`, `Equals`, `GetHashCode`, `Rest`, `ToString`, or canonical `ItemN`).
Such elements keep their positional name. Other expressions do not infer names.
Explicitly annotated tuple targets retain their declared element names.
Each element uses its corresponding target type for implicit conversion.
For example, `let pair: (byte, int) = (250 + 5, 0)` is valid. Both `256`
and a nonconstant `int` require an explicit conversion in the first slot.
A method reference needs a compatible callable type in its own slot.

Tuple types may nest or participate in other type constructs such as unions or
nullability. On .NET they map to `System.ValueTuple`; neoCLR uses its structural
tuple representation. This is a runtime mapping difference, not separate tuple
syntax.

## Function types

Function types describe callable values so they can be stored, passed as
arguments, or returned from other functions. Their syntax mirrors a lambda
signature: a comma-separated parameter list followed by `->` and the return
type.

```raven
let applyTwice: ((int -> int), int) -> int
let thunk: () -> unit
let comparer: (string, string) -> bool
```

In declaration-oriented lists, a newline may separate entries where an explicit
separator would otherwise appear. Omitting the separator between entries on the
same line is an error.

Single-parameter functions may omit the surrounding parentheses:

```raven
let increment: int -> int
```

The return portion may itself be any Raven type. Nested arrows associate to the
right, so `int -> string -> bool` is parsed as `int -> (string -> bool)`.

On .NET, function annotations map to delegates. When the parameter and return
types match an existing declaration (including the built-in `Func`/`Action`
families), the compiler binds to that delegate. Otherwise it synthesizes an
internal delegate with the appropriate signature so interop with .NET remains
transparent. Parameter modifiers and names are not permitted inside a function
type; specify only the types that flow into and out of the function. A named
parameter such as `(value: int) -> int` is diagnosed rather than silently stripped.
Names inside a tuple-valued parameter remain valid, for example
`((first: int, second: string)) -> bool`. Parser recovery retains invalid names and
comments so diagnostics and editor source positions remain accurate. A `unit`
return represents an action with no meaningful result.

On neoCLR, function types use structural function signatures and the native
callable representation. They do not require a nominal .NET delegate declaration.
The parameter/result meaning is shared; runtime interop and supported conversions
follow the selected target.

Function-expression syntax, including explicit `func` expressions, lambda
shorthand, modifiers, and named recursive forms, is described under [Function
expressions](functions.md#function-expressions).

On .NET, when a function expression is target-typed by a delegate requirement (for
example, assignment to `Action<int>` or passing to a delegate-typed parameter),
Raven projects the function value to a compatible delegate. Built-in
`Func`/`Action` delegate shapes are displayed as function signatures in Raven
type displays, while custom delegate types remain visibly named delegates.

Union syntax and declarations are covered separately under [Unions](unions.md).
Function expressions and delegate selection are covered under
[Functions](functions.md), and span lifetime rules under [Spans and stack
allocation](spans-and-memory.md).

## Nullable types

The .NET nullable value wrapper exposes its own instance APIs, including
`GetValueOrDefault`, `HasValue` and `Value` (**.NET only**). These operate on the
wrapper without unwrapping; contained-value members still require explicit
nullable handling. See [nullable runtime members](../nullability.md#nullable-runtime-members-net-only).

Nullability is explicit and uniform. Append `?` when a reference or value type
may contain `null`:

```raven
let name: string? = null
let count: int? = 1
```

Plain `T` rejects `null`; `T?` accepts `T` or `null`. Nullable and non-nullable
forms are distinct during type checking and overload resolution.

For a value type, .NET represents `T?` as `System.Nullable<T>`. For a reference
type, the runtime representation remains `T` and nullable-reference metadata
records the annotation. This ABI difference does not change Raven's
source-level rules. The expression's static type remains `T?`; Raven does not
silently replace it with a separate flow-sensitive type after a null check.

When converting a value to a nullable value type, the underlying conversion
determines whether a cast is required. For example, `int` widens implicitly to
`long?`, while `long` to `int?` requires a cast. The same distinction applies
when both value types are nullable. See [nullable casts and unboxing](../nullability.md#nullable-value-conversions).

For an unconstrained generic parameter, `T?` is an annotation on `T`. Substituting
a value type preserves that value type's representation; it does not introduce
`System.Nullable<T>`. Conversions between that annotated substitution and the
underlying value type are identity conversions in both directions. A
struct-constrained `T?` retains nullable value storage and its lifted conversions.

Targets may disable nullable value declarations with
`<RavenAllowNullableValueTypes>false</RavenAllowNullableValueTypes>`,
`--no-nullable-value-types`, or
`CompilationOptions.WithAllowNullableValueTypes(false)`. RAV0407 then reports
“Value types can't be declared as nullable” for known value types, including
struct-constrained type parameters and explicit `System.Nullable<T>` declarations.
Nullable reference annotations remain valid. The default is `true`; the explicit
`--nullable-value-types` switch overrides a project restriction. This declaration
policy does not rewrite imported signatures or ban every inferred nullable value.
Unconstrained type parameters are not diagnosed as known value types.

Explicit `System.Nullable<T>` remains available when interop code needs the CLR
wrapper and its members. It is not the canonical Raven spelling of `T?`.
The wrapper is the top-level type in `System`. A nested declaration such as
`System.Container.Nullable<T>` has ordinary user-defined type semantics.

### Handling a nullable value

A successful typed binding creates a new non-null value:

```raven
func inspect(value: string?) {
    if let text: string = value {
        Console.WriteLine(text.Length)
    }

    if value is string text {
        Console.WriteLine(text.Length)
    }
}
```

By default, a direct `is null`, `is not null`, `== null`, or `!= null` check does not change
the static type of the checked storage. Dereferencing the original `value`
inside such a branch remains an error when it has type `string?`. Reference and
value types follow the same rule.

Testing alternatives such as `value is string or int` also leaves the
original storage nullable. To pass a non-null value to another method,
capture it first, for example `if value is object item && item is string or int`.
Use `item` inside the branch.

Projects can enable `<EnableIsNotNullNarrowing>true</EnableIsNotNullNarrowing>`
to narrow an immutable local or parameter inside the true branch of a direct
`value is not null` check. The declared symbol and uses outside that branch
remain nullable. This option does not narrow mutable locals or enable general
flow analysis through equality checks, boolean combinations, or early returns.
See [Opt-in compatibility narrowing](../nullability.md#opt-in-compatibility-narrowing).

Prefer `is null` and `is not null` for identity tests. `== null` and `!= null`
are valid but may invoke user-defined equality. An analyzer warns about that
difference for non-pointer values:

> This comparison may call a custom equality operator. Use `is null` or `is not
> null` to test null identity.

### Nullable suppression

On a propagation carrier, postfix `!` means [unwrap or fail](async-and-error-propagation.md#unwrap-or-fail).

Postfix `!` treats one nullable expression as non-null:

```raven
let name = service.TryGetName()! // string? becomes string
let value = optionalNumber!      // int? becomes int
```

For a nullable reference, suppression changes the static type without inserting
a runtime null check. For a nullable value type, it unwraps the value. The
effect applies only to the annotated expression and reports warning `RAV0403`
on that full expression.

An explicitly suppressed null literal can use an available reference target:
`func Missing() -> string => null!` is permitted and still returns null at
runtime. The same rule applies to typed initializers, assignments, and arguments
with a known reference parameter type. This does not make an ordinary `null`
assignable to a non-null type or permit null as a non-nullable value type.

Current implementation gap: an overloaded call whose candidates provide no
common reference target does not yet resolve a `null!` argument correctly. This
is an overload-resolution gap, not an intended restriction on null suppression.

The reference-type behavior has the same runtime intent as C#'s null-forgiving
operator: `!` does not validate a non-null assertion. A null reference remains
null, and a later dereference can fail. Raven's nullable value-type behavior is
an extension: `int?` becomes `int` by extracting `Nullable<int>.Value`, which
throws `InvalidOperationException` when no value is present. C#'s `!` alone
does not perform that extraction. See the
[C# null-forgiving operator reference](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/operators/null-forgiving).

Raven recommends `Optional<T>` when absence is an intentional part of a domain
API. Nullable types remain useful for .NET interoperability and gradual
adoption. See [Nullability and absence](../nullability.md).

## Generics

Generic types and functions declare placeholders inside `<...>`:

```raven
class Box<T> {
    val Value: T { get; }

    init(value: T) {
        Value = value
    }
}

func identity<T>(value: T) -> T => value

let box = Box<string>("hello")
let number = identity(42) // T is inferred as int
```

Type parameters are in scope throughout their declaration. Constructed generic
types preserve their type arguments. On .NET they use ordinary CLR generic
instantiations and interoperate directly with .NET libraries; neoCLR uses native
generic metadata and runtime support.

In a type annotation, qualifying a name with its namespace or containing
type does not supply missing generic arguments. For example, given
`class Outer { public class Box<T> {} }`, use `Outer.Box<int>` for a box
of integers. Writing `Outer.Box` here produces RAV0305. This rule leaves
[type pattern inference](fundamental-patterns.md#type-and-binding-patterns)
and explicit open generic imports unchanged.

A call can provide type arguments explicitly or let Raven infer them from
arguments and the expected result. If those inputs do not produce one
consistent choice, the type arguments must be written.

Each part of a qualified type argument must resolve and be accessible at
the use site. If `Outer.Secret` is private to `Outer`, both
`Box<Outer.Secret>()` and `Box<Outer.Secret>.Number` report RAV0500
on `Secret` outside that scope.

### Generic parameter attributes

Attributes precede a type parameter's variance modifier and name, for example
`class Holder<[Tag] T>` or `func Read<[Tag] U>() -> int`. They bind to the
individual parameter and must permit `AttributeTargets.GenericParameter`.
Normal duplicate-attribute and argument validation applies. Semantic-model
queries expose the attributes on `TypeParameterSymbol`; CLR emission writes
custom attributes on the corresponding `GenericParam` row. Attributes on a
parameter do not become attributes on its containing type or method.

### Intersection types

**neoCLR only:** intersection types in value and signature positions.

`A & B` describes a value satisfying every constituent bound. A structural union
`A | B` requires one alternative; an intersection requires all its bounds.
Intersection types use neoCLR's structural type representation. Their current
implementation limits are documented in the
[compiler notes](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/intersection-types.md); these are not permanent
language restrictions. Ordinary .NET rejects intersection types in value/storage
positions. Its generic-constraint shorthand below remains supported.

### Constraints

The spelling `A & B` is supported as a conjunction of ordinary generic
constraints on both targets, equivalent to comma-separated bounds with every
bound required. It binds more tightly than `A | B`; parentheses can group nested
conjunctions. For example, `where T: A & B` and `where T: A, B` require the same
bounds. On .NET this does not create an intersection runtime type or permit
`A & B` in parameter, result, field or local type positions.

Semantic queries on a constraint conjunction expose the normalized intersection
of its bounds, while the type parameter retains individual `ConstraintTypes`.
This compiler representation does not imply runtime intersection support.
Constraint conjunctions accept interfaces and at most one distinct class bound;
class bounds cannot accompany `struct`. Invalid combinations report RAV0364.

Constraints restrict acceptable type arguments. They can follow a type
parameter after `:` or appear in a `where` clause:

```raven
class Repository<TContext: class, IDisposable> {
    init(context: TContext) {
        // ...
    }
}

func parse<T>(text: string) -> T
    where T: IParsable<T>
    => T.Parse(text, null)
```

`class` requires a reference type and admits nullable references. `struct`
requires a non-nullable value type and excludes `Nullable<T>`. Nominal class
and interface constraints require the argument to inherit or implement those
types. Several constraints are conjunctive.

An expression of type `T` can access the instance properties and indexers
provided by its constraints. For example, `where T: IList<int>` permits
both `items[0]` and `items[0] = 42` when `items` has type `T`. An indexer
with only a getter does not permit assignment.

Constraints also make static abstract interface members available through a
type parameter, as in the `IParsable<T>` example.

Raven-authored interfaces can declare bodyless static functions and getter
properties, which are implicitly abstract. The `abstract` modifier is optional.
Static operator declarations can also form interface requirements. A generic
consumer uses the constrained type parameter as the receiver (`T.Create()` or
`T.Zero`); unary and binary operator lookup considers that parameter's static
abstract requirements, including inherited interface requirements. Instance
member lookup also includes inherited interfaces of the constraint. Matching implementations must be static and have compatible
signatures. These calls emit CLI `constrained.` dispatch rather than a call to an
abstract interface slot without a concrete implementing type.

For example, the following contract can support an addition algorithm:

```raven
interface Addition<T> {
    static val Zero: T { get; }
    static func +(left: T, right: T) -> T
}

func add<T>(left: T, right: T) -> T where T: Addition<T>
    => left + right + T.Zero
```

This requires runtime support for static abstract interface dispatch. It does not
make arbitrary interface static members concrete operators, supply default
implementations, or enable such dispatch on older CLR runtimes. Runtime Contract
configuration is unchanged; target backends must independently support the emitted
CLI contract. Constraint classification uses the semantic interface/class kind
rather than querying a constructed reflection signature type, including configured
target-metadata emission. The focused `StaticInterfaceContractTests` exercise authored metadata,
constrained static methods, readonly properties, unary/binary operators and invalid
implementations on the supported host runtime.

Constraint satisfaction is transitive: substituting one constrained type
parameter for another carries its constraint set. A violation identifies the
type argument and unmet constraint.

Storage annotations validate constructed generic types recursively, including
generic arguments, containing types, and array, nullable, and by-reference
element types. A declaration need not construct an instance to enforce its
type argument constraints.

Function-specific constraint forms and ordering are described under [Generic
functions](functions.md#generic-functions).

### Variance

An interface or delegate type parameter may be covariant with `out`,
contravariant with `in`, or invariant when no modifier is written:

```raven
interface Mapper<in TSource, out TResult> {
    func Map(source: TSource) -> TResult
}
```

Covariance allows `Producer<Derived>` where `Producer<Base>` is expected.
Contravariance allows `Consumer<Base>` where `Consumer<Derived>` is expected.
Invariant constructed types remain unrelated even when their arguments inherit
from one another.

The rules apply equally to Raven declarations and imported .NET metadata. For
example, `IEnumerable<string>` converts to `IEnumerable<object>`, while
`IComparer<object>` can be used where `IComparer<string>` is required.

When type arguments differ, variance requires a reference conversion.
An unconstrained `T` might be a value type, so `Func<T>` cannot widen to
`Func<object>`, and `Action<object>` cannot substitute for `Action<T>`.
A class constraint such as `where T: Root` establishes reference semantics.
The same requirement applies to `T[]` widening to `object[]` when array
covariance is enabled.

Generic method inference also respects these variance positions. For example,
if `Pick<T>(value: T, comparer: IComparer<T>)` receives a non-nullable `string`
and an `IComparer<string?>`, it infers `T` as `string`. The comparer accepting
null does not make the value nullable. Reversing the parameter order gives the
same result. Covariant inputs and invariant constraints still contribute their
own type and nullability requirements.

## Target typing and inference

Target typing lets surrounding code determine a type. It is used by literals,
collection expressions, leading-dot construction, function expressions, method
references, and control-flow expressions.

Inferred unions are normalized so their branch set remains stable across
compilations. Literal expressions use their primitive type without a target,
while control-flow branches contribute their types and may infer a union.

See [Expressions and type inference](expressions-and-inference.md) for the full
set of inference rules.

## Conversions

An implicit conversion is allowed when it cannot lose the intended value under
Raven and .NET rules. Common implicit conversions include:

* identity conversion
* `null` to a nullable type
* `T` to `T?`
* widening numeric conversions
* a reference to a base class or implemented interface
* boxing a value type
* conversion to a compatible union branch
* variant conversions on covariant or contravariant generic types

When converting to a union, the source must convert to at least one branch. When
converting from a union, every possible branch must convert to the destination.
These rules also participate in assignment and overload selection.

### Explicit casts

Use a cast when a conversion can fail or lose information:

```raven
let widened = (double)1
let narrowed = (int)3.14
let text = value as string
```

A widening cast can determine an inferred type or the type used by an
operator. For example, with two `int` operands, `(long)last - first` performs
the subtraction in `long`. Assigning `last - first` to a `long` variable
widens the result after the subtraction.

`(T)expression` performs the requested conversion and throws
`InvalidCastException` when a runtime reference conversion fails. Nullable
reference operands use the same underlying reference conversion as in C#:
null remains null, and a successful cast preserves object identity. The written
target determines the result's static type, so an explicit cast to nonnullable
`T` is an assertion, not a runtime null check. The original storage remains
nullable; implicit nullable-reference narrowing is still rejected.

Unrelated interface types admit an explicit reference conversion: one runtime
object can implement both interfaces. This does not establish an implicit
conversion or an inheritance relationship. A typed property pattern can test
that second interface and reads its members only after the runtime type test
succeeds.

`expression as T` attempts a reference or nullable conversion and produces `null` when it
fails. A nullable reference operand is valid: a null operand produces null, and
the result remains nullable even when the written target type is non-nullable.
The operand is evaluated once. This also applies to the null literal.
Both `null as string` and `null as string?` produce a null `string?` value.

## Overload resolution

When several callable candidates are applicable, Raven compares the implicit
conversions required for their parameters. Identity conversions are preferred
over numeric widening, followed by reference and boxing conversions.
User-defined conversions are considered last. If no applicable candidate is
strictly better, the call is ambiguous.

When candidates in the same overload set use
`System.Runtime.CompilerServices.OverloadResolutionPriorityAttribute`, Raven
first keeps only candidates with the highest priority, then performs the normal
conversion and specificity comparison. This applies to Raven declarations and
imported .NET methods.

Calls, named arguments, optional arguments, and collector parameters are covered
under [Calls](invocations.md). Method-reference overload selection is described
under [Functions as values](functions.md#functions-as-values).

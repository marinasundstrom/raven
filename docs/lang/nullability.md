# Nullability and absence

Raven treats nullability as part of an expression's static type. A value of
type `T?` must be explicitly unwrapped, pattern-bound, converted, or suppressed
before it can be used as `T`.

Raven encourages programs to model intentional domain absence with `Optional<T>`
and expected failure with `Result<T, E>`. Nullable types remain important for
.NET interoperability, reference state, and gradual adoption.

In Raven's modeling vocabulary, `null` describes runtime null state rather
than a domain-level “possibly absent” case. Use `Optional<T>` when absence is a
meaningful state of the application instead of carrying that meaning in a null
reference.

> Use `Optional<T>` when absence is part of the domain. Use `T?` when null is part
> of an interoperability or storage contract. Handle either form explicitly.

This distinction does not remove the practical tools needed at a nullable
boundary. A nullable value has a null case and a `T` case, so code can match
and extract its value similarly to handling an option or union case. The
similarity is in how the cases are eliminated, not in their representation or
meaning. Raven also supports conditional access, explicit suppression, and
opt-in `is not null` narrowing. `T?` describes a CLR null state, while
`Optional<T>` makes domain absence an explicit case in the program's model.
Raven can enforce that distinction strictly because it does not need to
preserve a legacy nullable-unaware source model.

## One unified nullable type model

`T?` means that a value of `T` may also be null. Raven applies that rule
uniformly to reference and value types:

```raven
let name: string? = ReadName()
let count: int? = ReadCount()
```

Both declarations have a nullable wrapper in Raven's symbol model. Their CLR
representations differ: a nullable reference uses .NET nullable metadata,
while a nullable value uses the conventional `System.Nullable<T>` ABI shape.
That platform distinction does not create two source-language type systems.

Raven's type system is its own semantic model, designed to interoperate with
the .NET type system. `TypeInfo.Type` is the authoritative type of an
expression. Raven does not publish a second flow-sensitive type or nullability
result for the same expression.

## Nullable values must be handled explicitly

A member of the contained `T` cannot be accessed through `T?`:

```raven
func PrintLength(value: string?) -> unit {
    // RAV0402: Nullable value must be unwrapped
    WriteLine(value.Length)
}
```

An extension method can accept the nullable value itself. For example, a .NET
extension declared as `IsPresent<T>(this T? value) where T : struct` can be
called as `value.IsPresent()` when `value` has type `int?`. The extension
receives the original value, including null. Overload resolution checks the
receiver parameter’s nullability. Accessing a member of the contained type
still requires explicit handling.

Prefer a pattern that both checks the value and introduces a non-null binding:

```raven
func PrintLength(value: string?) -> unit {
    if let text: string = value {
        WriteLine(text.Length)
    }
}
```

A direct type pattern has the same useful property:

```raven
if value is string text {
    WriteLine(text.Length)
}
```

The original storage remains `string?`; `text` is a separate `string` value.
This rule is predictable for locals, mutable variables, properties, and values
whose backing storage another call or thread could change.

This intentionally differs from C# nullable flow analysis and from languages
that smart-cast sufficiently stable storage after a null check. C# needed a
migration-friendly analysis for an existing nullable-unaware ecosystem. Raven
starts with nullable types as a strict source-language distinction: checking a
storage location does not change its type. A successful pattern names the
non-null value that subsequent code may use.

By default, null checks remain valid conditions but do not change a value's
type:

```raven
if value is not null {
    WriteLine(value.Length) // error: value is still string?
}

if value != null {
    WriteLine(value.Length) // error: value is still string?
}
```

These familiar .NET forms can still select a branch. Bind the checked value to
use it as non-null. Equality checks may also invoke user-defined equality;
`RAV9015` can replace an equality comparison with the stricter `is null` or
`is not null` form when that distinction matters.

### Opt-in compatibility narrowing

Projects that consume null-oriented .NET APIs and need the familiar direct
null-check style can opt into a narrow compatibility feature:

```xml
<EnableIsNotNullNarrowing>true</EnableIsNotNullNarrowing>
```

With that option, a direct `value is not null` check narrows a stable local or
parameter only inside the true branch:

```raven
if value is not null {
    WriteLine(value.Length) // value is string here
}
// value is string? again here
```

The declared symbol remains `string?`; `TypeInfo.Type` for references inside
the guarded branch is `string`, which also gives hover the contextual type.
This option does not enable a general nullable flow engine: it does not infer
through assignments, loops, early exits, equality operators, or arbitrary
boolean expressions. `if let` and type patterns remain the canonical Raven
forms because they introduce a stable, explicit non-null binding.

The option changes the spelling of the proof for stable storage, not the
strictness of nullable types. Code must still establish the `T` case before it
can use a `T?` as `T`; Raven does not adopt C#'s broader flow-based flexibility.

This remains an interop/storage facility, not a domain-modeling recommendation.
Use `Optional<T>` when a Raven value may meaningfully be present or absent; use
nullable types when the underlying contract genuinely permits a null reference.
Code that only needs to continue through a nullable member chain can use `?.`
without enabling compatibility narrowing.

## Match every nullable state

`match` makes all states visible in one place:

```raven
let description = match value {
    string text => "Length: ${text.Length}"
    null => "No value"
}
```

For a nullable closed hierarchy, exhaustiveness includes every permitted leaf
type plus `null`:

```raven
let description = match value {
    SubClassA a => Describe(a)
    SubClassB b => Describe(b)
    null => "No value"
}
```

An open hierarchy also needs a base-type or discard arm:

```raven
let description = match value {
    SubClassA a => Describe(a)
    SubClassB b => Describe(b)
    null => "No value"
    BaseClass other => DescribeUnknown(other)
}
```

Use `_` instead when the remaining non-null value is intentionally ignored.

## Explicit escape hatches

Conditional access handles a nullable receiver without changing the receiver's
type. It also permits defensive access on a non-nullable reference, for example
when guarding against a null supplied by external .NET code. The result remains
nullable, and the receiver's annotation is unchanged. Non-nullable value types
still require ordinary access (or a nullable value-type receiver):

```raven
let length: int? = value?.Length
```

Member, invocation and index access that follow `?.`, `?(` or `?[` belong to
its conditional branch:

```raven
let length: int? = name?.Trim().Length
let first: char? = name?.ToCharArray()[0]
```

The receiver is evaluated once. If it is null, the rest of the chain (including
argument and index expressions) is skipped. Each additional conditional access
checks its own receiver. Ordinary `.` still requires a nonnullable intermediate
value. Parentheses end the chain: `(name?.Trim()).Length` attempts ordinary access
on `string?` and requires unwrapping. Postfix `!` applies to the conditional
result rather than extending its access chain.

Postfix `!` explicitly suppresses nullability for one expression and reports
warning `RAV0403`:

```raven
let length = value!.Length
```

When calling or indexing an explicitly suppressed value, parenthesize it:
`(callback!)(args)` and `(array!)[index]`. The unparenthesized forms
`callback!(args)` and `array![index]` are macro-shaped syntax, not ordinary value
access. Conditional invocation `callback?(args)` and conditional indexing
`array?[index]` remain valid and skip the operation when the receiver is null.

For references, `!` inserts no runtime null check. For nullable value types,
it extracts the underlying value and throws `InvalidOperationException` if
the value is absent. This value-type extraction goes beyond C#'s
null-forgiving operator; see [Nullable suppression](spec/type-system.md#nullable-suppression).

Suppression is appropriate only when the programmer has knowledge the type
does not express. Prefer a pattern when the program can prove the state.

## .NET metadata boundaries

Raven imports and emits .NET nullable annotations so public contracts retain
their ABI meaning:

- nullable metadata determines whether an imported type is `T` or `T?`;
- `[MaybeNull]` makes an imported call result statically nullable when the
  underlying type can represent null;
- `[AllowNull]` and `[DisallowNull]` affect accepted input values;
- conditional flow attributes such as `[NotNullWhen]`, `[NotNullIfNotNull]`,
  and `[MemberNotNull]` do not refine Raven storage locations.

The last rule is an intentional language boundary. Raven consumes the contract
that determines a value's static type, but it does not adopt C#'s contextual
null-state machinery.

Generic substitution preserves Raven's unified nullable symbol while retaining
the projection selected by the original CLR signature. For example, an
unconstrained `T?` constructed with `int` is still `int?` in the Raven semantic
model, but it projects to CLR `int` because the generic signature cannot become
`Nullable<int>`. A `T?` whose type parameter has a value-type constraint
projects to `Nullable<T>`. The same projection is used by conversions and
emission, so constructed symbols, hover information, and emitted calls agree.

On .NET, `values.Min!` on a `SortedSet<int>` suppresses the annotation
on the result. The getter already returns an `int`, so suppression leaves
the stored value unchanged. By contrast, `!` on an actual `int?` reads
`Nullable<int>.Value` and throws if the value is absent. Both expressions
still produce the suppression warning `RAV0403`.

This distinction is especially important at metadata boundaries. C# nullable
annotations on an unconstrained type parameter are imported as Raven nullable
types for a unified API experience, while their original underlying-type
projection is retained. Concrete `int?` continues to project to
`System.Nullable<int>`, and concrete `string?` continues to project to CLR
`string` with nullable metadata.

Compiler API consumers can inspect this distinction without depending on an
internal symbol implementation:

```csharp
if (type.TryGetNullableUnderlyingType(out var underlyingType))
{
    var projection = type.GetNullableAbiProjection();
    // AnnotatedUnderlyingType or NullableValueType
}
```

`GetNullableAbiProjection()` is total: it returns `None` for a non-nullable
type, `AnnotatedUnderlyingType` for nullable reference types and nullable
unconstrained type parameters, and `NullableValueType` for types represented as
`System.Nullable<T>`. ABI projection is not part of semantic symbol
identity. `SymbolEqualityComparer.Default` compares Raven nullability but treats
two nullable types with the same underlying semantic type as equal even when
their CLR projections differ. `SymbolEqualityComparer.IgnoringNullability`
additionally ignores the nullable decoration. Emitters and other CLR-boundary
consumers must query the projection explicitly.

## Prefer `Optional` for domain absence

If a missing value is an expected application state, represent it in the API:

```raven
func FindCustomer(id: CustomerId) -> Optional<Customer> {
    // ...
    None
}

let message = match FindCustomer(id) {
    Some(let customer) => "Found ${customer.Name}"
    None => "Customer not found"
}
```

`Optional<T>` gives absence a named, closed shape and supports exhaustive
matching. `Result<T, E>` serves the corresponding role when an operation can
fail with useful error information.

Do not mechanically replace every nullable type at a .NET boundary. A program
can accept `string?`, handle it once with a pattern, and pass a `string` or
`Optional<string>` into the rest of its domain code.

The built-in `RAV9012` analyzer identifies simple nullable code that may be
better expressed with `Optional`. Analyzer severity is configurable through
`.editorconfig`; the meaning of `T?` is not configurable.

Continue with [Pattern matching](features/patterns.md),
[Raven.Core and `Optional`](../compiler/raven-core-library.md), and
[Analyzer configuration](../compiler/analyzers/configuration.md).

## Nullable runtime members (.NET only)

For nullable value types, .NET's `System.Nullable<T>` instance APIs operate on
the wrapper itself and do not require unwrapping:

```raven
func ReadCount(value: int?) -> int => value.GetValueOrDefault(7)
func HasCount(value: int?) -> bool => value.HasValue
```

`GetValueOrDefault()` returns the contained value or `default(T)`;
`GetValueOrDefault(fallback)` returns the fallback when absent. `Value` throws
`InvalidOperationException` when absent. These APIs do not apply to nullable
references. Members of the contained value still require explicit handling.
The neoCLR target owns its nullable representation and runtime APIs separately.

## Nullable value conversions

Adding `?` to a value type preserves the conversion required for its present
values. A narrowing conversion such as `long` to `int?` still needs a cast.

**.NET only — nullable unboxing.** Given `value: object?`, the expression
`(int?)value` produces null for a null reference and the original integer for
a boxed `int`. A boxed `long` throws `InvalidCastException` even if its value
would fit in an `int`. Unboxing checks the runtime type before any numeric
conversion can take place.

## Explicit reference casts

An ordinary `(T)value` cast accepts a nullable reference operand when its
underlying reference type has the requested conversion. It retains the CLR
behavior: null passes through, an incompatible runtime type throws
`InvalidCastException`, and a compatible object retains identity. The written
target is the expression's static type. Like reference suppression, an explicit
cast can assert a nonnullable result without checking for null. This does not
refine the original nullable storage or enable implicit annotation narrowing.

# Raven for C# developers

You can keep using .NET collections, tasks, and libraries. Start with the
differences that affect a port. Raven classes are closed to inheritance by
default, `let` prevents reassignment, and some .NET calls expose failure
through a return value.

For a runnable first look, start with the [language tour](introduction.md).
Use the [language reference](lang/spec/index.md) for the complete rules.
These examples target Raven 0.1.18; see [release compatibility](status.md).

<a id="gradually-adopt-idiomatic-raven"></a>
<a id="a-quick-translation-table"></a>

## What carries over, and what changes

| Area | Familiar foundation | Raven choice to notice |
| --- | --- | --- |
| Application structure | Top-level statements are available in both languages | Functions can also be declared directly in a namespace |
| Objects and data | Classes, interfaces, structs, records, generics, and mutable objects | Ordinary classes require `open` or `abstract` to permit inheritance |
| Locals | Type inference and reassignment | `let` prevents reassignment; `var` permits it |
| Decisions | Conditions and structural patterns | Blocks and `if` expressions can produce values; the final expression can supply the function result |
| Absence and failure | Nullable types and exception handling | `Optional<T>`, `Result<T, E>`, and postfix `?` make absence and expected failure explicit |
| Framework calls | The same .NET libraries and CLR methods | Selected APIs have Raven projections, such as `TryParse` returning `Optional` |
| Patterns | Constants, comparisons, destructuring, and guards | `let` introduces a capture; `== existingValue` compares with an existing variable |
| Async and resources | `Task`, `await`, and disposal | `use` scopes disposal; `try expression` captures exceptions as a result |

Records, pattern matching, function-valued dependencies, and top-level code
are useful in C# too. Choose them for what they model. Their presence alone
is not a reason to redesign a working application when moving to Raven.

An `if` expression can infer an interface from one branch when the
other branch returns a struct that implements it. On .NET, for example,
choosing between an `IEnumerable<int>` and an `ImmutableArray<int>`
preserves the interface and boxes the array only when selected.
See [type inference](lang/spec/expressions-and-inference.md#type-inference).

Generic method inference respects declared variance. Passing a non-null string
alongside `IComparer<string?>` does not by itself make the inferred value type
nullable; swapping the parameter order preserves the result. See
[variance and inference](lang/spec/type-system.md#variance).

## Entry points do not require a `Program` class

As with C# top-level statements, a small Raven program can start directly:

<div data-raven-playground="source"></div>

```raven
import System.Console.*

WriteLine("Hello from Raven")
```

A named entry point can be a plain `func Main() -> ()`. The `()` return type
is Raven's `unit`: an operation with no meaningful result.

## Utility classes become plain functions

A reusable operation can live in a namespace without a static utility class.
Put behavior on a type when it needs that type's state or encapsulation.

<div data-raven-playground="source"></div>

```raven
import System.Console.*

func normalizeCarrier(name: string) -> string {
    name.Trim().ToUpperInvariant()
}

WriteLine(normalizeCarrier("  raven express  "))
```

The final expression supplies the result. An explicit `return` is also valid.
As in C#, a call to a guard such as `ArgumentNullException.ThrowIfNull(value)`
can supply the text `value` for its omitted caller-expression argument.
As in C#, a final `params` parameter may follow optional parameters.
See [functions](lang/spec/functions.md#caller-information) for caller attributes and optional parameters.

## Inject one operation as one function

Both languages support passing behavior as a value. Raven spells a function
type directly, for example `() -> Task<decimal>`:

```raven
import System.Threading.Tasks.*

async func isTooHot(read: () -> Task<decimal>, limit: decimal) -> Task<bool> {
    let temperature = await read()
    return temperature > limit
}
```

Use a function parameter for a single operation. An interface is useful for a
contract with related operations; a class can own state and resources.

## DTOs become explicit data shapes

Records provide structural equality in both languages. Raven supports record
classes and record structs. Reference versus value representation and
structural equality are separate choices; a record class still has structural
equality. A record also does not make every referenced object deeply immutable.

## Domain primitives become domain types

A validated domain value can be represented by an ordinary record with a
restricted constructor. This design is useful in either language. Raven's
`Result` and case shorthand make the possible outcomes explicit:

```raven
union YearError {
    case OutOfRange(value: int)
}

record struct Year private (Value: int) {
    static func Create(value: int) -> Result<Year, YearError> {
        if value < 1 {
            return .Failure(.OutOfRange(value))
        }
        return .Ok(Year(value))
    }
}
```

See [data modeling](lang/features/data-modeling.md) for the choice between
records, ordinary classes, and unions.

## Absence becomes `Optional`

Use `Optional<T>` when absence is part of the domain contract. Nullable types
remain available for APIs that use null. `None` and `Some(null)` describe
different states when the payload type itself permits null.

<div data-raven-playground="source"></div>

```raven
import System.Console.*

let message = int.TryParse("8080") match {
    .Some(let port) => "Port: $port"
    .None => "No port supplied"
}

WriteLine(message)
```

This call demonstrates a Raven-specific framework projection: the selected
`TryParse` overload returns `Optional<int>` without an `out` variable. Projections
use explicit mappings backed by Raven.Core; they do not rewrite every method
whose name starts with `Try`. Set `RavenFrameworkProjections` to `None` in the
project file to use the ordinary CLR signatures instead.

Raven's nullable checking also differs from C#. By default, use a pattern to
obtain a non-null binding. With `<EnableIsNotNullNarrowing>true</EnableIsNotNullNarrowing>`,
a direct `is not null` check can narrow a stable local or parameter inside its
true branch. It does not provide general flow analysis for arbitrary properties.
Postfix `!` suppresses nullability for one expression and reports `RAV0403`.
For references it adds no runtime check; for nullable value types it extracts
the underlying value and throws if no value is present.
See [nullability](lang/nullability.md) for the exact boundary rules.

## Expected failure becomes `Result`

`Result<T, E>` puts expected failure in the return type. Postfix `?` extracts
the successful payload or returns the failure from the enclosing function.
The enclosing return type must support that propagation.

<div data-raven-playground="source"></div>

```raven
import System.Console.*

func parsePort(text: string) -> Result<int, string> {
    int.Parse(text) match {
        .Ok(let port) when port > 0 && port <= 65535 => .Ok(port)
        .Ok(_) => .Failure("Port must be between 1 and 65535")
        .Failure(_) => .Failure("Port must be a number")
    }
}

func endpoint(text: string) -> Result<string, string> {
    let port = parsePort(text)?
    return .Ok("http://localhost:$port")
}

WriteLine(endpoint("8080"))
WriteLine(endpoint("invalid"))
```

`int.Parse` is another selected framework projection. For other throwing calls,
`try expression` captures an exception as a result. `(try expression)?` composes
capture with propagation; each `?` handles one carrier layer.
Ordinary `try`/`catch` remains available.

## Postfix `!` also unwraps carriers

On `Result<T, E>` and `Optional<T>`, `value!` means **unwrap or fail**: it returns
`T` from `Ok`/`Some`, or throws `InvalidOperationException` on .NET. The operand
is evaluated once; `value!.Member` accesses the payload. The enclosing function
can return an ordinary type. Use `?` to return the residual to a compatible caller.

This differs from C# null-forgiving syntax. Raven still uses nullable suppression
for nullable operands: a reference assertion adds no runtime check, while a
nullable value type is extracted. Native neoCLR uses terminal failure for carrier
unwrap. See the [complete example and type table](introduction.md#unwrap-a-value-or-fail-with).

## State plus payload becomes a union

A union associates each alternative with the data it needs. Use an enum for
named constants, a union for alternatives with payloads, and an open class or
interface when external implementations should extend the model.

Enum constant access also supports a value named after its enum type: a property
`Format: Format` does not prevent `Format.Markdown` from naming the enum constant.
The access does not evaluate the property getter. See
[enum declarations](lang/spec/enum-declarations.md#enum-names-shared-with-values). The same type interpretation
also applies to static fields and properties when the simple value name has the
same type; the value's getter is not evaluated. See
[static data access](lang/spec/classes-and-members.md#type-names-shared-with-values-in-static-data-access).

Raven targets .NET 11's union and closed-hierarchy contracts and also supports
.NET 10 through Raven.Core compatibility metadata. One difference is intentional:
Raven supports closed interfaces, while C# 15 / .NET 11 RC 1 does not. A C# caller
can consume such an interface as an ordinary interface, but cannot rely on C#
recognizing the same closed family for exhaustive analysis. See
[closed hierarchies and interoperability](lang/spec/inheritance-and-partial-types.md)
and [unions](lang/spec/unions.md) for the supported shapes and limitations.

## Immutability is the visible default

`let` prevents reassignment of a local binding; `var` allows it. Neither makes
a referenced list, dictionary, or object deeply immutable. Use mutation when
it expresses the operation clearly, and choose the binding keyword accordingly.

## Pattern matching replaces scattered inspection

As in C#, patterns can combine structural inspection with guards. In Raven,
introducing a capture is explicit even when its type can be inferred:

<div data-raven-playground="source"></div>

```raven
import System.Console.*

func describePort(port: int, preferred: int) -> string {
    port match {
        == preferred => "Preferred port"
        let other => "Alternative: $other"
    }
}

WriteLine(describePort(8080, 8080))
WriteLine(describePort(9000, 8080))
```

`== preferred` uses ordinary equality semantics. `let other` declares a new
binding. Constants can appear directly; an existing variable needs an explicit
comparison. See [patterns](lang/spec/fundamental-patterns.md).

## Classes are still the Raven way when the domain has objects

Classes remain appropriate for identity, state, lifetimes, and encapsulation.
Ordinary classes are closed to inheritance by default; mark an extensible base
class `open` or `abstract`. Raven uses `sealed` for a closed family of subtypes,
with an optional `permits` list. This differs from C#'s `sealed`, which prevents
subclassing altogether.

On modern .NET, an override of a getter-only property or indexer can return
a more specific reference type, just like a method override. Both declarations
must be getter-only. See [covariant overrides](lang/spec/inheritance-and-partial-types.md#generic-and-covariant-method-overrides).

## A practical decision sequence

Start with the shape the application needs: a function for an operation, a record
for structural data, a union for alternatives, or a class for identity and state.
Use `Optional` and `Result` when absence and failure belong in the public contract.
These choices can coexist with ASP.NET Core, LINQ, NuGet libraries, and existing
C# assemblies.

Continue with [the language tour](introduction.md),
[domain modeling](lang/domain-modeling.md), or the
[language reference](lang/spec/index.md).


Qualified property patterns can be used directly in control-flow headers, for
example `if value is not Models.Item { Value: not null } { return false }`.
The first clause tests members and the second block is the statement body. See
[property patterns](lang/spec/sequence-and-property-patterns.md#property-patterns).

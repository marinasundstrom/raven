# Literals and fundamental expressions

This article covers casts, compile-time type and name queries, default values,
and Raven's string literal forms.

## Cast expressions

Explicit casts request a conversion to a specific type and use C# syntax.

```raven
let d = (double)1
let i = (int)3.14  // numeric narrowing
let s = obj as string
```

`(T)expr` performs a runtime check and throws an `InvalidCastException` when the value cannot convert to `T`. Use this form for downcasts, numeric narrowing, or unboxing scenarios.
`expr as T` attempts the conversion and returns `null` (or a nullable value type) instead of throwing on failure.

Explicit casts also select applicable user-defined conversion operators. Nullable
reference annotations do not hide operators declared on either underlying type;
applicability still uses the annotated parameter and return types. For example,
`(string?)attribute` can call the imported operator for an `XAttribute?` value,
including null input. An applicable operator controls the conversion result;
reference annotations do not turn that call into a null-short-circuit operation.
The same rule applies to implicit conversions in arguments and returns.
When both reference types have nullable annotations, the selected operator
still runs for a null input. Nullable value types retain their lifting rules.

When multiple conversion operators apply, Raven prefers implicit operators.
Within the remaining set, a winner must be at least as good as each alternative
on both the input and the result, and strictly better on at least one of them.
An exact parameter or result type is preferred. If both the source and the
destination declare the same exact implicit conversion, the conversion is
ambiguous. Discovering the same declaration more than once counts only once.

When a name in parentheses could also be a value, start the cast operand
on the same line as the closing parenthesis. In `(T)value`, the parser reads
a cast. A line break or closing brace after `(value)` leaves the name grouped.

Parenthesized names joined by `|` or `&` can also be ordinary bitwise
expressions. They form a composite-type cast only when followed on the same
line by an expression operand. A following binary operator, member access,
or statement on the next line keeps the parenthesized expression intact.
For example, `value & ~(Flags.A | Flags.B)` does not consume the next
statement as a cast operand. Intersection types remain neoCLR-only; this
parsing rule also preserves ordinary bitwise expressions on .NET.

For unions, an explicit cast from the carrier to a member/case type is also
permitted as an assertion-style extraction:

```raven
let value: Either<int, string> = 42
let left = (int)value
```

This conversion succeeds only when the carrier currently holds the requested
member/case type; otherwise it throws `InvalidCastException`. It is an explicit
union extraction conversion, not a subtype or inheritance conversion.

### neoCLR runtime carrier (development)

On the neoCLR target, an explicit cast from the selected core
`System.Runtime.Value` extracts its exactly represented type. A mismatch produces
a runtime fault; `TryGet<T>()` is the recoverable alternative. This does not coerce
numbers, downcast a reference, or select a structural union's active alternative.
Packing is explicit through `Value.From<T>`; casting Value to Value is identity.
Application-defined namesakes do not receive this conversion. The ordinary .NET
rules above remain unchanged. See the [native compiler contract](../../compiler/neoclr-cli-bridge.md#source-owned-value-transport-2026-11-14)
for ownership, storage restrictions and validation.

## `typeof` expressions

The `typeof` operator produces the runtime [`System.Type`](https://learn.microsoft.com/dotnet/api/system.type)
for a compile-time type. The operand must be a type syntax—predefined, user-defined,
tuple, nullable, or union—and is not evaluated. The expression always has type
`System.Type`. Using a namespace or otherwise invalid type yields a binding
diagnostic.

```raven
let textType = typeof(string)
let listType = typeof(System.Collections.Generic.List<int>)
```

`typeof` is useful when reflecting over metadata or when passing type objects to
APIs such as `Activator.CreateInstance`.

## `sizeof` expressions

The `sizeof` operator produces the size, in bytes, of a compile-time type. The
operand must be a type syntax and is not evaluated. The expression always has
type `int`.

```raven
let intSize = sizeof(int)       // 4
let charSize = sizeof(char)     // 2
```

## `nameof` expressions

The `nameof` operator produces the **unqualified source name** of a symbol as a `string` at compile time. The operand is **not evaluated**; instead, the compiler validates the operand syntactically and semantically and substitutes the referenced symbol’s name.

The operand may refer to:

* a local variable or parameter
* a field or property
* a method, function, or event
* a type or type member
* a qualified or member-accessed symbol

The result of a `nameof` expression is always of type `string` and is a compile-time constant.
Every segment must resolve. An overloaded method can end the chain, as in
`nameof(Console.WriteLine)`. A method group cannot serve as the receiver
of another segment, so `nameof(Console.WriteLine.Missing)` is invalid.

An instance member may be named through its declaring type, for example
`nameof(System.AttributeUsageAttribute.AllowMultiple)`. No instance is required
because the operand is not evaluated. Ordinary accessibility and inherited-member
lookup still apply; this does not permit reading instance members through a type
in runtime expressions.

A qualified operand may begin with a local or parameter, as in
`nameof(value.Length)`. Its receiver resolves in the current lexical scope,
including constructor initializer arguments, without evaluating that receiver.

```raven
let x = 42
let name = nameof(x)          // "x"

let text = nameof(System.Console.WriteLine)
```

When applied to a member access, only the **final identifier** is returned:

```raven
nameof(System.Collections.Generic.List<int>)   // "List"
nameof(Console.WriteLine)                      // "WriteLine"
```

Using `nameof` with an invalid operand (such as a literal, invocation, or arbitrary expression) produces a binding diagnostic. Because `nameof` is evaluated at compile time, it cannot observe runtime state and has no side effects.

`nameof` is commonly used for diagnostics, argument validation, logging, and reflection-friendly APIs where symbol names must remain stable under refactoring.

Macros are compile-time symbols rather than runtime types or values.
`nameof(quote)` therefore produces `"quote"` when that imported alias resolves,
while `nameof(Raven.Macros.Quote)` produces `"Quote"`. A macro cannot be used as
the operand of `typeof`; doing so reports that the macro is not a type.

## Default expressions

`default` produces the zero-initialized value for a type. Use the explicit form
`default(T)` to request the default value for a known type `T`. The target-typed
literal `default` instead relies on the surrounding context—such as a variable
annotation, a return type, or an argument position—to supply the type. When no
target type is available, the compiler reports `RAV2011` because the literal
cannot be inferred.

For reference types and reference-constrained type parameters, `default`
produces `null`. That value can flow to nullable targets, but a non-nullable
target requires an explicit nullable suppression (`!`) and reports `RAV0403`.

```raven
let zero = default(int)
let emptyText: string? = default
let requiredText: string = default!
```

## String literals

```raven
let hello = "Hello, "
Console.WriteLine(hello + "World!")
Console.WriteLine("Hello, " + 2)
```

String literals recognize the standard escape sequences shown below as well as
Unicode escapes. Use `\uXXXX` or `\UXXXXXXXX` for fixed-width hexadecimal
escapes, or `\u{...}` for variable-length scalars up to `0x10_FFFF`. Each escape
expands to the corresponding UTF-16 sequence, so `"\u{1F600}"` produces the 😀
emoji.

| Escape | Meaning |
| --- | --- |
| `\\0` | Null character |
| `\\a` | Alert (BEL) |
| `\\b` | Backspace |
| `\\t` | Horizontal tab |
| `\\n` | Line feed |
| `\\v` | Vertical tab |
| `\\f` | Form feed |
| `\\r` | Carriage return |
| `\\"` | Double quote |
| `\\'` | Single quote |
| `\\\\` | Backslash |
| `\\$` | Literal dollar sign in interpolated strings |

### Multiline string literals

A multiline string literal is written with triple double quotes and can span
any number of lines:

```raven
let text = """
    Line one
    Line two
"""
```

Multiline literals are raw: their contents are taken as written and escape
sequences are not decoded. A sequence such as `\n` therefore remains a
backslash followed by `n`.

Multiline literals can interpolate values using the same `$identifier` and
`${expression}` forms as ordinary strings.

Indentation trimming applies equally to plain and interpolated multiline
strings, so indentation used to align the source does not become accidental
leading whitespace in the value.

The delimiters may appear on their own lines or immediately next to content.
The first matching closing delimiter ends the literal. Reaching the end of the
file first produces an unterminated-string diagnostic.

Trivia and comments may appear adjacent to the delimiters but are not part of the literal value.

## String interpolation

A braced hole can request a format and a signed alignment. For example,
`"id=${id,6:D3}"` displays integer 7 as `id=   007`. A negative width
left-aligns the field. Width is a constant Int32 expression. The neoCLR renderer accepts −65,536 through 65,536.
The format text after the colon can be empty. A plain hole uses ordinary display.
Expressions run once, in source order, and each value is displayed before the
next expression runs. On neoCLR alignment counts graphemes and formatted holes
use the composite formatting culture. On .NET alignment follows String.Format. For example,
`${id,2 + 3:D2}` combines a constant width expression with a type-defined
format. Each target supports the format strings its own types implement.
[.NET interpolation conventions](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/tokens/interpolated).



Embed expressions directly into strings using `${...}` without requiring a prefix.
For simple identifiers, a shorthand `$identifier` form avoids the braces.

```raven
let name = "Alice"
let age = 30
let greeting = "Hello $name!"
let msg = "Name: ${name}, Age: ${age}"
Console.WriteLine(msg)
```

On .NET, a direct interpolation with holes prefers a parameter marked through
its type with `System.Runtime.CompilerServices.InterpolatedStringHandlerAttribute`
over an otherwise equally good `string` overload. A stored string or plain
literal continues to select `string`. Recompiling a caller after adding a
handler overload can therefore change which method runs.

Raven constructs the handler with the UTF-16 literal length and hole count.
`InterpolatedStringHandlerArgumentAttribute` can forward earlier by-value
parameters and the reference-type instance receiver (the empty name). A
constructor ending in `out bool` can disable all appends. When enabled,
`AppendLiteral` receives decoded text and `AppendFormatted` receives each
hole's value, with named `alignment` and `format` arguments when present.
An append returning false skips subsequent parts. In either case the receiving
method still runs with the constructed handler. See the [.NET handler
pattern](https://learn.microsoft.com/en-us/dotnet/csharp/advanced-topics/performance/interpolated-string-handler).

On .NET, a `System.FormattableString` or `System.IFormattable` destination
captures a composite format and its arguments. Each hole evaluates once, in
source order, when the capture is created. Rendering can happen later and can
use a different culture each time. Alignment, format clauses and literal braces
are preserved.

```raven
let amount = 12.5
let message: System.FormattableString = "cost ${amount:F2}"
let french = message.ToString(System.Globalization.CultureInfo.GetCultureInfo("fr-FR"))
```

Among otherwise equally good overloads for a direct interpolation, a .NET
handler takes precedence over `string`, then `FormattableString`, then
`IFormattable`. An inferred string local renders immediately. Pass the
interpolation directly or give the local an explicit capture type to retain
the arguments.

On neoCLR, an interpolation with holes can also bind to the core library's
`System.Text.FormattableText` parameter. When applicable overloads are
otherwise equally good, this expression prefers the capture parameter over a
`string` parameter. A plain literal and a stored string select the string
overload. An inferred local initialized by interpolation still holds a string.
A caller can request a capture explicitly with a typed local. Adding a capture
overload can change which method is selected on recompilation.

For a guarded structured log call, the selected method's guard runs before the
inline capture. If enabled, holes evaluate once in source order. If disabled,
no hole evaluates. A separately created capture has already evaluated its holes.

Escapes inside the literal portions of an interpolated string follow the same
rules as ordinary string literals, ensuring Unicode escapes work uniformly in
both forms. Use `\$` to emit a literal dollar sign when the following characters
would otherwise start an interpolation. For instance, `"Price: \$${amount}"`
produces `Price: $` followed by the `amount` value instead of treating the
escaped dollar as the start of its own interpolation.

Interpolated strings preserve Unicode content from both left-to-right and
right-to-left scripts. Literal segments keep their original characters so that
text such as Japanese kana or Arabic phrases stay intact around the embedded
expressions.

```raven
let name = "ليلى"
let city = "دبي"
let welcome = "\u200Fمرحبا ${name}! أهلا بك في ${city}"
```

The `\u200F` right-to-left mark keeps the greeting flowing correctly even when
mixing scripts in the same interpolated string.

### Rendering one capture on .NET and neoCLR

| Operation | .NET | neoCLR |
| --- | --- | --- |
| Capture type | `System.FormattableString` | `System.Text.FormattableText` |
| Inspect captured data | `Format` and `GetArguments()` | `Parts` and the `InterpolationPart.Field` pattern |
| Render with invariant culture | `message.ToString(CultureInfo.InvariantCulture)` | `message.Render(Culture.Invariant)` |
| Render in Swedish | `message.ToString(CultureInfo.GetCultureInfo("sv-SE"))` | `message.Render(Culture.SwedishSweden)` |

Both samples capture `"Readings ${meter.Next():N2} / ${meter.Next():N2} $unit"`.
The two calls to `Next()` run left to right at capture time and return 1 and 2.
Before rendering, both samples sum the captured integers to get 3. On .NET,
`$unit` occupies position `{2}` in the composite format. On neoCLR, the field
retains the identifier `unit` alongside its value `kPa`.
Each render applies `N2` to those same values using the supplied culture.

The invariant render produces `Readings 1.00 / 2.00 kPa` and the Swedish render produces
`Readings 1,00 / 2,00 kPa`. The read count stays at two after both renders.

[.NET sample](../../../samples/strings/string-interpolation-capture.rav) · [neoCLR sample and expected output](https://github.com/marinasundstrom/neoCLR/tree/main/samples/interpolation-capture)

### Tagged-template parameters on neoCLR

A parameter or explicit destination of type `System.Text.TaggedTemplate`
captures a direct interpolation with holes. Each source site shares one
`TemplateShape` across evaluations in the same execution. It contains the
decoded literal segments and their source spelling in `RawSegments`, with
matching indexes even around adjacent and boundary holes. Multiline raw segments
retain indentation and original line endings. Each evaluation creates a new set of positional values in
left-to-right order. A format clause leaves the original value available
to the tag. A function accepting this parameter can return any type.
[Runnable neoCLR sample](https://github.com/marinasundstrom/neoCLR/tree/main/samples/interpolation-capture)

## Encoded string literals

An encoded string literal applies an encoding suffix directly to a string or
multiline string literal and produces bytes instead of a `string`.

```raven
let utf8 = "Hello"u8
let ascii = "Hello"ascii
```

The suffix must appear immediately after the closing delimiter with no
intervening whitespace.

Raven first evaluates the literal text, including ordinary escape decoding, and
then encodes its Unicode scalar values. The result has type `byte[]`.

Encoded string literals are constant expressions when the underlying string
literal is constant.

Supported encodings:

* `u8` — UTF-8 encoding, emitted without BOM.
* `ascii` — ASCII encoding. If any character is outside the ASCII range
  (`> 0x7F`), the compiler reports an error.

```raven
let data = "Pågen"u8
let ok = "Hello"ascii
let error = "Pågen"ascii // compile-time error
```

Raw/multiline non-interpolated string forms can also be encoded. Interpolated
string literals are not valid with encoding suffixes.

```raven
let ok = """
Hello
World
"""u8

let name = "World"
let error = "Hello ${name}"u8 // compile-time error
```

The resulting `byte[]` contains exactly the encoded bytes of the literal text.
The compiler does not add a BOM or null terminator.

Interpolation is intentionally excluded from encoded literals to keep their
behavior deterministic and compile-time-friendly. When text must be computed at
runtime, construct the string first and encode it explicitly through runtime
APIs such as `System.Text.Encoding.UTF8.GetBytes(...)` or
`System.Text.Encoding.ASCII.GetBytes(...)`.

### Fixed-width integral casts

Explicit casts are available between sbyte, byte, short, ushort, char, int, uint,
long and ulong. Existing implicit conversions are preferred where available; this
does not extend the implicit-conversion matrix. Ordinary numeric emission narrows
by retaining destination bits and widens according to source signedness. In
particular `(long)uintValue` zero-extends, while `(ulong)negativeInt` sign-extends
before storing the 64-bit result. This slice does not add a checked-context feature
or native-integer conversions.

This follows the integral conversion model described in the
[C# numeric conversion reference](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/numeric-conversions).
It is also needed when an alternative target supplies its own primitive metadata;
no host wrapper operators are required for these built-in casts.

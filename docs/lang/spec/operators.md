# Operators

Operators combine, compare, transform, or assign values. Raven follows familiar
.NET arithmetic and comparison conventions and adds language-specific operators
for pipelines, ranges, null handling, error propagation, and from-end indexes.

```raven
let total = price * quantity + shipping
let last = values[^1]
let page = values[10..20]
let normalized = input |> Trim() |> Normalize()
```

## Reference identity comparisons

After applicable overloaded operators are considered, `==` and `!=` compare
reference identity when the operand types have an identity or standard reference
conversion in either direction. Nullable reference annotations do not change this
rule. Thus an `object?` can be compared with `DBNull.Value`; unrelated sealed
classes without such a conversion remain invalid. Two interfaces may be compared
when an explicit reference conversion exists. Boxing and user-defined conversions
alone do not make the built-in reference operator applicable.

This follows the [C# reference equality rules](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/expressions).

## Precedence

Precedence determines which parts of an expression are grouped together when
parentheses are absent. For example, `a + b * c` means `a + (b * c)` because
multiplication binds more tightly than addition.

From lowest to highest precedence:

1. Pipeline: `|>`
2. Assignment: `=  +=  -=  *=  /=  %=  &=  |=  ^=  <<=  >>=  >>>=  ??=`
3. Null-coalescing: `??`
4. Logical OR: `or`, `||`
5. Logical AND: `and`, `&&`
6. Bitwise OR: `|`
7. Bitwise XOR and AND: `^  &`
8. Equality and relational: `==  !=  <  >  <=  >=`
9. Type tests: `is  as`
10. Range and shifts: `..  ..=  <<  >>  >>>`
11. Additive: `+  -`
12. Multiplicative: `*  /  %`
13. Cast: `(T)expression`
14. Prefix: `+  -  !  not  ~  await  fixed  stackalloc  typeof`
15. Postfix: call `()`, member `.`, element access `[]`, nullable suppression
    `!`, and propagation `?`

Standalone postfix propagation has a special boundary at `await` and `try`:
`await Foo()?` is `(await Foo())?`, and `try Foo()?` is `(try Foo())?`.
The propagation wraps the complete prefix expression. Explicit parentheses
can place it inside the operand, as in `await (Foo()?)` or `try (Foo()?)`.
Conditional access keeps its usual postfix grouping.

Assignments associate from right to left. Other binary operators associate from
left to right unless their feature article states otherwise. Use parentheses
when they make the intended grouping clearer to a reader.

## Nullable value equality

When an applicable `==` or `!=` overload explicitly accepts nullable
value operands, it receives those operands, including nulls. Otherwise,
Raven can lift an operator declared on the underlying value types.
Both operands are evaluated once, left to right. When both values are
present the lifted comparison calls the corresponding operator. Two
absent values compare equal, and one absent value compares unequal,
without calling the underlying operator.

## Nullable numeric comparisons

With .NET nullable value types, `<`, `>`, `<=`, and `>=` produce `bool`, including
when just one operand is nullable. The result is `false` if either operand is
null. Otherwise, Raven compares the values using the ordinary numeric promotion
rules. Both operands are evaluated once, left to right, even when the first is
null. Floating-point comparisons with NaN remain false, including `<=` and `>=`.

```raven
let count: int? = null
let hasItems = count > 0 // false
let withinLimit = count <= 10 // false, not true
```

This describes nullable numeric values; it does not unwrap `Optional` or `Result`
carriers. See [nullable types](type-system.md#nullable-types) for target availability.

## From-end indexes

Prefix an integer expression with `^` to create a `System.Index` that counts
from the end of a sequence:

```raven
let last = values[^1]
let secondFromEnd: System.Index = ^2
```

The operand must be implicitly convertible to `int`. The result retains its
`System.Index` type even without a target annotation.

When an array is indexed from the end, Raven computes the position from the
array's length. The receiver and index operand are each evaluated exactly once.

The prefix is adjacent: `^1` is valid, while `^ 1` is not. Syntax normalization
preserves this adjacency, including in range endpoints.

## Ranges

Use `..=` for an inclusive range and `..` for a half-open range
whose upper bound is excluded:

```raven
let inclusive = 3..=5
let range = 3..^5
let halfOpen = 3..10
let head = ..3
let tail = 3..
let all = ..
```

Either bound may be omitted with `..`; `..=` requires its upper bound. Bounds may
be prefixed with `^` to count from the end. Each
written bound must be implicitly convertible to `int` and is evaluated once,
from left to right. The expression retains its `System.Range` type when no
target type is supplied.

Ordinary boundaries use `Index.FromStart`; `^` boundaries use
`Index.FromEnd`. Omitting a boundary produces the corresponding
`Range.StartAt`, `Range.EndAt`, or `Range.All` shape.

A vector (`T[]`) accepts one range argument:

```raven
let middle = values[2..5]
```

On .NET, this produces a new array containing a copy of the selected elements.
On neoCLR, it produces a ref-like `System.Span<T>` view that borrows the array
storage. This runtime distinction affects aliasing and lifetime; the slice is
not an array copy on neoCLR.

Strings also accept a single range and return the selected substring. Bounds count
UTF-16 code units, just like ordinary string indexing; slicing does not expand or
validate surrogate pairs. Empty selections return an empty string. Reversed or
out-of-bounds selections throw `ArgumentOutOfRangeException` on .NET. A slice is a
value, not writable storage. The receiver is evaluated once before the range.

```raven
let tail = "compiler"[3..]
let middle = "compiler"[1..=3]
```

String slicing is currently implemented on .NET. Native neoCLR string slicing
remains an implementation gap, not permanent language exclusivity.

Other receivers resolve `[]` through their indexers, so overloads accepting
`Index` and `Range` can coexist. Applicable ordinary indexer overloads take
priority. An ambiguous lookup reports RAV0121 and stops. It cannot fall
back to implicit indexing. If no overload accepts a single `Index` argument,
a receiver with an accessible
integer indexer and readable instance `int Length` or `int Count` property can
use implicit indexing. `Length` takes precedence over `Count`.

```raven
let last = values[^1]       // also works for List<T>
values[^1] += 1
```

The receiver and index are evaluated once, followed by the length getter and
`Index.GetOffset(length)`. A compound assignment reuses that offset for its
getter and setter, evaluating the right operand between those calls. Mutable
value-type receivers retain their original storage. These rules also apply to
an `Index` value held in a variable or passed as a parameter. They do not add
implicit range slicing to arbitrary indexers.

Inside a collection expression or `for` source, a numeric range is enumerated
instead of being stored as a `Range` value. See [Collection
expressions](collection-expressions.md) and [Control-flow expressions and
loops](control-flow-expressions.md#range-loops).

Inclusive ends are converted to equivalent exclusive `System.Index` boundaries
using checked arithmetic. Inclusive `^0` and negative distances are invalid;
`..=^1` includes the last element. See [range lowering](../../compiler/range-endpoints.md).

## Bitwise operators

Raven supports bitwise complement `~`, bitwise `&`, `|`, and `^`, and shifts
`<<`, `>>`, and `>>>`.

* `~` is defined for `int` and `long`.
* `&`, `|`, and `^` are defined for `int`, `long`, `bool`, and matching enum
  operands.
* After promotion, `<<`, `>>`, and `>>>` accept an `int`, `uint`, `long`, or
  `ulong` left operand and an `int` shift count.

Smaller integral operands are promoted to `int` before applying a numeric
bitwise operator. Convert the result explicitly when a byte-sized value is
required by an API or protocol.

When both operands are `bool`, `&`, `|`, and `^` evaluate both sides without
short-circuiting and return `bool`. Enum operands must have the same enum type,
and the result keeps that type.

Compound assignments `&=`, `|=`, and `^=` apply the corresponding operator
after evaluating the assignment target once.

Target-typed leading-dot syntax is convenient for enum flags:

```raven
let flags: BindingFlags = .Public | .Instance | .Static
let grouped: BindingFlags = .Public | (.Instance | .Static)

func withBinding(flags: BindingFlags) {
    // ...
}

withBinding(.Public | .Instance)
```

## Ambiguous-looking forms

* `(<expression>)` is a parenthesized expression. A comma, including a trailing
  comma, makes it a tuple instead.
* `<` begins type arguments only in a type context. Elsewhere it is the
  less-than operator.
* The left side of assignment must be an assignable expression—such as an
  identifier, member, or element access—or an assignment pattern such as
  positional deconstruction.
* From-end indexes are adjacent prefix forms: write `^1`, not `^ 1`.
* Prefix `+` and `-` are also adjacent: write `+3` and `-2`, without whitespace
  between the operator and operand.

Custom operator declarations and overload selection are described under
[Parameters, overloading, and
operators](parameters-overloading-and-operators.md#operator-declarations).

## Numeric signedness

Primitive division and remainder use the promoted operand type's signedness.
Right shift extends the sign bit for signed integers and inserts zero bits for
unsigned integers. For example, dividing the largest `uint` by two yields
`2147483647`, and shifting it right by one yields the same value. Raven emits the
corresponding signed or unsigned CLI instructions; this is ordinary CLR behavior,
not a neoCLR-specific lowering rule. See [CLI arithmetic and shift rules](https://ecma-international.org/publications-and-standards/standards/ecma-335/).

### Unsigned right shift and shift assignment

`>>>` shifts in zero bits, including for signed operands; `>>` retains the sign
for signed operands. Both preserve the promoted left operand type. Shift counts
convert to `int` and are masked to five bits for 32-bit values or six for 64-bit
values. `<<=`, `>>=` and `>>>=` evaluate the target once and convert predefined
shift results back to its storage type. `%=` uses the remainder operator.
User-defined `>>>` uses the standard `op_UnsignedRightShift` metadata name.

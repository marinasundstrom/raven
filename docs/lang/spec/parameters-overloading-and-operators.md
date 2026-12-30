# Parameters, overloading, and operators

Parameters describe the values a function accepts. Defaults and overloads let
an API support common variations without requiring a different name for every
call, while operators let suitable domain types use familiar expression syntax.

Method, constructor, and accessor parameters are immutable by default. They
behave like `let` bindings: the compiler rejects assignments that attempt to
rebind an ordinary by-value parameter. Ordinary method/function parameters do not
accept `val` or `var`; those binding keywords are reserved for primary-constructor
property promotion. Copy an input into a mutable local when reassignment is needed.
Use the by-reference modifiers below when mutation of caller storage is intended.

```raven
func clamp(min: int, value: int, max: int) -> int {
    // value = ...    // error: parameters are immutable by default
    return Math.Max(min, Math.Min(value, max))
}

func TryParse(text: string, out result: int) -> bool {
    result = 0      // ok: the parameter explicitly opts into mutation
    /* ... */
}
```

Declaring a parameter with `ref`, `out`, or `in` passes the argument by
reference. The callee receives an alias to the caller's storage and callers
write `ref value`, `out value`, or `in value` at the call site. A writable
`ref` argument can also satisfy an `in` parameter. Plain parameters are
readonly. `ref` parameters can be read and assigned, `in` parameters are
readonly aliases, and `out` parameters must be assigned before the method
returns. These modifiers already imply by-reference passing, so their declared
types stay plain: use `ref value: int`, not `ref value: &int`. Explicit
`&Type` parameters remain available when the by-reference type itself is the
intended type annotation.

Assignment is checked on every normally returning path. When a returned `match`
or `if` expression forwards an `out` parameter, every arm that returns normally
must assign it. Assignments in a successful arm guard count for that arm; an
assignment confined to another arm does not. Throwing arms do not return to the
caller and therefore do not require an assignment. Parentheses and conversions
preserve these rules. For example, `result = Set(out value)` assigns both
output parameters on normal completion. In `result = flag && Set(out value)`,
the call can be skipped, so that statement alone does not guarantee assignment
of `value`.

An output argument can declare its local at the call site:

```raven
TryParse("42", out let value)
```

The declaring call initializes `value`. A `let` or `val` binding cannot be
reassigned or passed as a writable `ref`/`out` argument afterward; use
`out var value` when subsequent writes are needed. The selected overload
supplies the local's type. An undeclared output has no input type for generic
inference and does not resolve overloads that differ only in their output types.

For a named output argument, the matching parameter supplies the type
regardless of argument order. For example, given `Copy(text: string,
out count: int)`, the call `Copy(out let count: total, text: "hello")`
declares `total` as an `int`.

When a call supplies the subject of an `if let` or `while let` statement,
its output locals belong to the enclosing block. The call runs before the
match, so those locals remain available even when the pattern fails.
The pattern's own captures are scoped to the successful branch or loop body.

```raven
if let text: string = Read(out let count) {
    return text.Length
}
return count
```

Use `out _` to ignore an output without introducing a local name:

```raven
let valid = TryParse("42", out _)
```

Each output discard receives separate temporary storage of the selected
parameter's type. A discard supplies no type for generic inference and does not
choose between overloads that differ only in output type. `ref _` and `in _`
remain invalid because they require an existing input storage location.

```raven
func Increment(ref value: int) -> () {
    value = value + 1
}

var total = 41
Increment(ref total)
Console.WriteLine(total) // prints 42
```

Low-level APIs may additionally use `scoped` parameters to restrict managed
reference lifetimes. This is a specialized memory-safety feature; see
[Ref structs and ref safety](ref-structs-and-ref-safety.md#scoped-parameters-and-locals)
for its syntax and escape rules.

## Method overloading

Use overloading when the same operation makes sense for different sets or types
of arguments.

Functions and methods may share a name as long as their parameter counts or
types differ. Member methods may also differ in generic arity: `Read(string)`,
`Read<T>(string)` and `Read<T, U>(string)` are distinct declarations. Generic method parameters
are compared by position. For example, `Read<T>(value: T[])` and
`Read<U>(value: U[])` have the same signature. Return types alone do not
distinguish declarations. Overload resolution selects the best match based on argument
types, `out`/by-ref modifiers, and nullability. Ambiguous calls produce a
diagnostic.

When applicable overloads accept different parameter types, a one-way implicit
conversion between those types makes the source type the better conversion
target for that argument. Inheritance-distance heuristics must not reverse
that preference. This includes normal-form `params` array arguments: a derived
reference-type array can prefer a base-element array parameter over an
`IEnumerable<Base>` parameter. Other arguments must still agree on the best
overload. Inheritance-distance comparisons include interfaces inherited through
base classes as well as interfaces declared directly on the argument type.

When a parameter and argument refer to the same nested type, method type
inference also compares their containing types. For example, passing an
`ImmutableArray<int>.Builder` to a parameter of type `ImmutableArray<T>.Builder`
supplies an exact bound of `int` for `T`, even though `Builder` declares no
type parameters of its own.

Framework-specific conversion and inference rules use full type and namespace
identity. At .NET API boundaries, unrelated types with short names such as
`Delegate`, `Span`, or `IReadOnlyList` do not acquire the framework type's rules.
Array element types can supply inference evidence for the standard
`System.Collections.Generic.IReadOnlyCollection<T>` and `IReadOnlyList<T>`
interfaces as well as the supported mutable collection interfaces.

```raven
class Printer {
    func Print(x: int) -> () => Console.WriteLine(x)
    func Print(x: string) -> () => Console.WriteLine(x)
}

Print(42)
Print("hi")
```

## Default parameter values

Use a default value when most callers should be able to omit an optional
argument.

Methods, constructors, and other function-like members may specify default
values for trailing parameters using `= expression`. Optional parameters follow
the same rules as top-level functions: once a parameter provides a default, all
subsequent parameters in the list must also supply defaults. The expression is
restricted to compile-time constants, including the built-in numeric
expressions described below. The resulting value must convert to the
parameter type using an implicit conversion. When the
expression fails these checks, the compiler reports an error and treats the
parameter as required.

## Operator declarations

Types can define operators when an operation has a clear meaning in ordinary
expression syntax, such as adding two vectors.

Classes and structs can declare overloadable operators using function-style
syntax where the operator token is the function name:
`static func <operator>(...) -> ...`.
Supported static operator tokens are `+`, `-`, `*`, `/`, `%`, `^`, `&`, `|`,
`<<`, `>>`, `>>>`, `true`, `false`, `==`, `!=`, `<`, `<=`, `>`, `>=`, `!`, `~`, `++`, `--`.
Operators mirror methods: they take a parenthesized parameter list, optional
return-type arrow, and either a block body or expression body. The parameter
count must match the chosen operator (unary or binary). Each operator or
conversion parameter requires an explicit type annotation (`RAV0921`).
Operator declarations
are supported in classes, structs, and [extensions](extensions.md#static-operators).

```raven
class Vector {
    static func +(left: Vector, right: Vector) -> Vector => Add(left, right)
    static func -(value: Vector) -> Vector { /* ... */ }
}
```

Conversions follow the same style:
`static func implicit(value: SourceType) -> TargetType` and
`static func explicit(value: SourceType) -> TargetType`.
These conversion members are resolved using the same lookup rules as other
static members.

When Raven lifts a value type’s user-defined `==` or `!=` to nullable
operands, it evaluates both operands once, from left to right. It calls
the selected operator only if both values are present. Two absent values
compare equal, and one absent value compares unequal to a present value.

When retaining a direct null check, prefer `is null` / `is not null` for strict
identity testing. Raven's analyzer recommends these forms over
`== null`/`!= null` and provides a code fix. This is a compatibility preference
within direct null checks, and neither form refines the checked storage. Typed
conditional bindings and type patterns remain the preferred way to introduce a
usable non-null binding. Pointer-like
comparisons are excluded from that recommendation.

## Explicit compound operators

Classes and structs can customize in-place compound assignment:

```raven
class Counter {
    public var Value: int = 0

    func +=(amount: int) {
        Value = Value + amount
    }
}

var counter = Counter()
let alias = counter
counter += 42 // alias.Value is now 42; counter was not replaced
```

Instance compound operators support `+=`, `-=`, `*=`, `/=`, `%=`, `&=`, `|=`, `^=`, `<<=`, `>>=` and `>>>=`.
These are public instance operators with exactly one by-value parameter and a
unit return type (omit the arrow or write `-> ()`). `static` and non-unit results
are errors. The RHS need not have the receiver's type. Normal implicit argument
conversions and overload ambiguity rules apply.

For a writable local, parameter, field or array element, an applicable explicit
compound operator takes precedence over binary-operator fallback. The receiver
and RHS are each evaluated once. Reference receivers preserve object identity;
value receivers are mutated in their storage. Immutable bindings remain invalid
assignment targets. If no explicit compound candidate is applicable, Raven uses
its existing binary operator and assignment path. Ambiguity is an error, not a
reason to fall back. Ordinary properties and indexers retain the binary-operation
and setter path; a getter result is not an addressable variable.

When Raven falls back to a binary operator, the operator can accept a
different right operand type from the location being updated. For example,
if `Counter + int` returns `Counter`, then `counter += 2` uses that operator
and stores the resulting `Counter`. Similarly, `text += 2` appends the
string representation of the integer. The location is evaluated once.
Predefined numeric operators retain their operand conversions and checked
overflow rules. Shift counts are bound independently of the storage type.

This follows the [C# 14 in-place compound operator model](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/proposals/csharp-14.0/user-defined-compound-assignment).
Raven keeps its existing unit-valued assignment expressions; it does not introduce
C#'s receiver-valued assignment result. Binary operators remain independent and
need not be declared alongside compound operators.

Current boundaries: extension and interface compound declarations, virtual/override
compound operators and complete checked-context lowering remain implementation gaps.
Instance increment/decrement, remainder and shift compounds are supported. These
gaps are not permanent target restrictions. No Runtime Contract switch is needed. See the
[compiler lowering contract](../../compiler/compound-operators.md).

## Invocation operator

An invocation operator makes an object callable. This is useful for objects
whose main job is to apply a configured operation.

Declaring a method named `self` makes instances of the type invocable with the
call operator `()`.

```raven
class Adder {
    func self(x: int, y: int) -> int => x + y
}

let add = Adder()
let sum = add(1, 2) // calls self(1, 2)
```

Invocation operators can themselves be overloaded by providing multiple `self`
methods with different parameter signatures.

### Binary operator operand conversions

A candidate binary user-defined operator requires supported implicit conversions
from both operands to its parameter types. The existence of an explicit conversion
is insufficient; write a cast when that conversion is intended. This follows the
[C# applicability rule](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/expressions#1245-binary-operator-overload-resolution).

For example, an operator taking `int` can accept a `byte` operand implicitly, while
a `long` operand requires a cast. Mixed `ulong` and signed integral operands do not
acquire an arithmetic or comparison operator merely because numeric metadata exposes
operator methods. Fixed-width implicit numeric conversions follow the C# table,
including `short` to `int`, `uint` to `long`, and `ulong` to floating-point or
`decimal`. Native-sized conversions remain a separate implementation boundary.
Integer-to-floating conversions can lose precision; accepting an implicit conversion
does not promise exact integer representation in the floating-point result.
See [C# numeric conversions](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/conversions#1023-implicit-numeric-conversions).

### Instance increment and decrement

Classes and structs may declare `func ++()` and `func --()` with no parameters
and unit result. These mutate writable variable storage. Prefix expressions
return the updated value; discarded postfix expressions also prefer these
instance operators. A consumed postfix expression uses the static one-parameter
overload to preserve the previous value. Properties and indexers use the static
overload and setter. Static and instance forms may coexist.

In a block expression, a postfix expression statement before the final
statement discards its result. For example, in `{ counter++; counter++ }`
used as a value, the first update prefers an instance operator and the
second uses the static operator to yield the previous value. Parentheses
around either update do not change that choice.

### Truth and conditional logical operators

Declare `static func true(value: T) -> bool` and `static func false(value: T) -> bool`
together on the containing type. They express definitely true and definitely false;
they need not be complements. Conditions (`if` and `while`) use `true` after
ordinary implicit Boolean conversion has been considered.

For `a && b` / `a and b`, `false(a)` decides whether to skip `b`; otherwise the
compiler calls `a & b`. For `a || b` / `a or b`, `true(a)` decides whether to
skip `b`; otherwise it calls `a | b`. The selected bitwise operator must have
identical parameter and result types. The left operand is evaluated once.
Direct `func &&`, `func ||`, `func and` and `func or` declarations are rejected;
migrate them to `&`/`|` plus the truth pair. This aligns both targets with .NET
operator metadata and conditional evaluation conventions.

## Optional-argument overload preference

When applicable fixed-arity overloads accept the supplied arguments through equivalent
parameter types, and no better conversion distinguishes them, prefer an overload
that needs no omitted default arguments over one that needs defaults. This rule
also applies to constructors and named arguments. It does not prefer fewer
omissions when both candidates require defaults, and it does not override a
better argument conversion.

## Checked operator declarations (development)

Place contextual `checked` after `func`: `static func checked +(a: Number, b: Number) -> Number`,
`static func checked explicit(value: Number) -> int`, or `func checked +=(rhs: Number)`.
Checked forms exist for unary `-`, `++`, `--`; binary `+`, `-`, `*`, `/`; explicit
conversion; and instance `++`, `--`, `+=`, `-=`, `*=`, `/=`. Other forms are rejected.
Each checked declaration requires an ordinary declaration in the same type with
matching parameter passing modes, parameter types, static/instance status and
return type. It can appear later or in another partial declaration.
Each signature uses the imports and aliases in scope at its own declaration.
The same rule applies to `true` and `false` pairs. Different aliases can
name the same type, and identical alias names can denote different types.

Checked declarations emit distinct standard .NET method names and preserve them in
symbol import/display. A checked declaration does not implicitly make arithmetic
in its body checked.

### Checked expressions (development)

`checked(expression)` enables overflow checking for built-in integer binary `+`,
`-` and `*`. `unchecked(expression)` restores ordinary arithmetic. The nearest
context wins; context does not flow into nested function bodies or called methods.
Floating-point arithmetic retains its ordinary behavior.

For user-defined binary `+`, `-`, `*` and `/`, a checked context first resolves
checked candidates. If none applies, ordinary candidates are used. Ambiguous
checked candidates remain an error; fallback must not hide ambiguity. Unchecked
expressions select ordinary operators. These rules also apply to imported methods.

`checked { ... }` and `unchecked { ... }` establish the same lexical context for
a statement block. Their bodies retain ordinary block scope and control flow;
the nearest expression or block context wins, and nested functions start fresh.

Integer overflow is checked at runtime. Compound assignments and increment/decrement
use their enclosing context for arithmetic, overload selection and small-integer
write-back conversions. Checked candidates are preferred, with ordinary fallback
only when none applies; ambiguity remains an error. Prefix returns the updated
value, consumed postfix returns the old value, and discarded postfix may use an
instance operator. Receivers and indices are evaluated once before read/modify/write;
overflow prevents the built-in write-back. An inner context on the right operand
does not change the compound operator's context. Built-in constant arithmetic follows the rules below.
Lifted nullable and pointer arithmetic in checked contexts are also diagnosed.

**.NET only — expression trees.** For built-in integer addition, subtraction and
multiplication, `checked` selects `AddChecked`, `SubtractChecked` and
`MultiplyChecked` respectively. The nearest context still wins. For example,
the first tree below throws `OverflowException` when its compiled delegate
adds one to `int.MaxValue`. The second wraps to `int.MinValue`.

```raven
import System.Linq.Expressions.*

let increment: Expression<System.Func<int, int>> = (x: int) => checked(x + 1)
let wrap: Expression<System.Func<int, int>> = (x: int) => checked(unchecked(x + 1))
```

This support covers the built-in operators. It does not extend checked
user-defined operator selection inside expression trees.


Checked unary `-` selects `op_CheckedUnaryNegation` when applicable, otherwise the
ordinary unary operator. Ambiguity is not a reason to fall back. For built-in
signed `int`/`long` negation, the minimum value overflows; small integers retain
normal promotion to `int`. Floating-point negation retains IEEE behavior, including
negative zero. Existing unsigned/native-integer unary admission is unchanged.
Nested `unchecked(...)` restores ordinary negation. On .NET, checked unary negation
in expression trees lowers to `NegateChecked`. Compile-time arithmetic evaluation
remains a separate gap.


Checked explicit numeric conversions validate the destination range, including
signed/unsigned crossings and floating-point to integer conversions. The source
signedness is preserved. Out-of-range values throw OverflowException on .NET;
conversion to floating-point retains normal rounding. Decimal retains its existing
conversion methods. Reference casts, identity conversions and unboxing keep their
ordinary behavior. Nullable and pointer conversions remain diagnosed with RAV0373.

In checked casts, each user-defined ordinary explicit conversion with a matching
checked declaration is replaced by that declaration before best-candidate selection.
Unpaired ordinary conversions and implicit conversions still compete. This follows
the [.NET conversion rules](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/conversions#1055-user-defined-explicit-conversions),
and differs from trying all checked arithmetic operators before ordinary operators.
Nested unchecked contexts restore ordinary selection; the context does not flow
into the selected conversion's body. Imported conversions use the same rules.

ConversionOperation.IsChecked reports the cast context. Built-in checked conversion
expression trees use ConvertChecked. Checked user-defined conversion trees remain
unsupported until their selected MethodInfo is carried into the tree.

Mutation overload selection follows the [.NET instance compound operator rules](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/proposals/csharp-14.0/user-defined-compound-assignment).
Raven assignments continue to yield unit. Nullable and pointer checked mutations
remain explicitly unsupported. The context does not impose transactional behavior
on user-defined operator bodies.

### Constant overflow

Resolved fixed-width integer `+`, `-`, `*`, unary negation and numeric casts are
checked at compile time when their operands are constants. Overflow reports
RAV0374, even outside an explicit checked context. `unchecked` expressions or
blocks permit integral wrapping; the nearest context wins. A nested function
starts with the default constant policy, even inside an unchecked block.

When character conversions resolve to `System.Char`, constant casts use unsigned
16-bit storage: `(int)'A'` is `65`, `(char)65` is `'A'`, and `(char)65536`
reports RAV0374. `unchecked((char)65536)` wraps to the zero character. This does
not enable numeric conversions for grapheme characters where those are disabled.

Const locals and fields retain evaluated values of these expressions, including
references to earlier constants. Evaluation uses resolved built-in types and never
executes user-defined operators or conversions. Decimal overflow remains an error
inside unchecked contexts; floating arithmetic keeps IEEE behavior. Out-of-range
unchecked floating-to-integer conversions are left to the backend.

This follows [.NET's constant overflow policy](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/statements/checked-and-unchecked).
This is not full C# constant-expression coverage: native-width/enum arithmetic remain separate compiler gaps.
Parameter defaults support these typed arithmetic forms and retain their evaluated
values in parameter metadata. Existing constant forms retain
their behavior. Runtime-dependent operands still use runtime overflow policy.

Constant evaluation also supports division, remainder, integral bitwise operations
and complement, and left/arithmetic-right/zero-filling-right shifts. Integer
division truncates toward zero and remainder has the dividend's sign. Integer and
decimal constant zero divisors report RAV0375, including unchecked contexts.
Shift counts are masked to five bits for 32-bit operands and six for 64-bit operands;
shifted-out bits are discarded even inside checked contexts. This follows the
[.NET arithmetic contract](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/expressions).

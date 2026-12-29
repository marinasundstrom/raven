# Conditionals and loops

Raven uses familiar conditionals and loops, with expression forms where a
construct needs to produce a value. Blocks introduce a local scope and evaluate
to their final expression, or to `()` when they have no final value.

```raven
let next = {
    let current = 10
    current + 1
}
```

When a block is used as a statement body, any final value is discarded.
A final conditional with an `else` also supplies a block expression's value:

```raven
let value = if outer {
    if inner { 1 } else { 2 }
} else { 3 }
```

This applies to `if let` as well. A conditional followed by a semicolon or another
statement retains statement behavior.

A parenthesized condition followed by a newline ends the header before a
non-block statement body. For example, `if (ready)` followed on the next line
by `value = 1` does not interpret `(ready) value` as a cast. Actual casts
within a header, such as `if (bool)ready { ... }`, remain valid.

In a header ending with a type test, a following block containing a single value
is the body, for example `if value is Widget { result } else { fallback }`.
A typed property pattern in the header requires its member colon, as in
`if value is Widget { Name: not null } { result } else { fallback }`.
The parser does not reinterpret an identifier-only body as a property pattern
with a missing colon. Outside headers, malformed property patterns retain their
ordinary diagnostic recovery.

## Conditional expressions

An `if` expression evaluates one branch and produces that branch's value.
Branches may be blocks or single expressions:

```raven
let label = if score >= 50 then "pass" else "fail"

let adjusted = if score > limit {
    limit
} else {
    score
}
```

`then` is an optional contextual keyword that explicitly separates the
condition from the successful branch. It is primarily intended for
value-producing conditionals with expression branches, especially when the
header and branch begin on the same line, but it may also precede a line-broken
branch or a block:

```raven
let label = if score >= 50 then
    "pass"
else
    "fail"

let clamped = if score > limit then {
    limit
} else {
    score
}
```

Because `then` is contextual rather than reserved, it remains available as an
identifier outside this position.

When the result is used, an `else` branch is required and the branch values
must have a compatible type. An empty collection branch can take its target
from the other branch's independently known type when there is no surrounding
target; see [collection expressions](collection-expressions.md). An `if` used
only for its effects may omit `else`.

A branch that exits with `return`, `throw`, `break`, or `continue` does
not supply a value to the conditional. When only one branch can reach
the end of the expression, its value determines the inferred type. The
return value is checked against the enclosing function's return type.

```raven
func HasText(value: object) -> bool {
    let text = if let s: string = value {
        s
    } else {
        return false
    }
    return text.Length > 0
}
```

Here `text` is a `string`. The `else` branch exits `HasText` before the
initializer completes.

An `if let` header tests a pattern and introduces its bindings in the successful
branch:

```raven
let value = if let Some(number) = option {
    number
} else {
    0
}
```

The value on the right is evaluated once. The leading `let`, `val`, or `var`
sets the binding mode for bare captures and an optional whole-pattern
designation. The bindings are visible only in the successful branch. An
`else` branch and statements after the conditional see any previous binding
of the same name. See
[Pattern matching](pattern-matching.md) for the complete pattern rules.

In an `if let` or `while let` statement, [output locals](parameters-overloading-and-operators.md)
declared by the call that produces the subject remain in the surrounding
block. Only the pattern captures require a successful match.

## `while`

`while` repeats its body while its condition is `true`:

```raven
var index = 0
while index < items.Length {
    Console.WriteLine(items[index])
    index += 1
}
```

A `while true` loop has no reachable endpoint unless its body contains a
reachable `break`. Other conditions are treated conservatively because they may
be false before the first iteration.

`while let` evaluates and matches a value before each iteration. A successful
match makes the pattern bindings visible in the body for that iteration.
A failed match ends the loop. Code after the loop sees any previous binding
of the same name.

```raven
while let Ok(value) = next() {
    Console.WriteLine(value)
}
```

As with `if let`, the leading binding keyword is required and controls bare
captures and an optional whole-pattern designation.

## `loop`

`loop` repeats indefinitely until a `break`, `return`, `throw`, or another
abrupt transfer leaves it.

```raven
var attempts = 0

loop {
    attempts += 1
    if attempts == 3 {
        break
    }
}
```

## `for`

`for` evaluates its collection once and visits each element. The target may be
a local name, a discard, an omitted target, or a pattern.

```raven
for item in items {
    Console.WriteLine(item)
}

for _ in items {
    recordVisit()
}

for in items {
    recordVisit()
}
```

A simple name gets its type from the collection's element type. Raven supports
arrays, `IEnumerable<T>`, the enumerator pattern through `Current`, and
non-generic enumeration with `object` elements. `let` and `val` are optional
for a simple target; `var` is not allowed. An explicit annotation constrains the
element type:

```raven
for item: int in values {
    Console.WriteLine(item)
}
```

The collection's element type must be implicitly assignable to the annotation.

In the .NET enumerator pattern, the compiler must be able to call the
enumerator factory and read the `Current` getter from the loop's scope.
`MoveNext()` must be an accessible, non-generic instance method with no
parameters that returns `bool`. An inaccessible member cannot establish
the pattern. A collection can still supply an accessible enumeration interface.

### Pattern targets

A pattern target runs the body only for matching elements. Non-matching
elements are skipped. Only names declared by the pattern enter the loop
body’s scope. All other names keep their enclosing bindings.

```raven
for (let x, 0) in points {
    Console.WriteLine(x)
}

for let Person(1, name, _) person in people {
    Console.WriteLine(person.Name)
    Console.WriteLine(name)
}
```

An outer `let`, `val`, or `var` supplies the binding mode for otherwise bare
captures and for an optional whole-pattern designation such as `person`.
Do not combine that outer mode with inline binding keywords in the same target.

### Range loops

A `for` target can iterate over an explicit or from-start range of integral,
floating-point, `char`, or `decimal` values. `..=` includes the end; `..`
excludes it. An omitted start means `0`. The end may not be omitted or use a
from-end bound.

```raven
for x in 0..=10 { }
for x in ..10 { }
for x in 0..10 by 2 { }
for x in 10..=0 by -3 { }
for x in 0..=10.0 by 0.1 { }
```

The optional `by` step must be non-zero and is only valid for a range loop.
The compiler reports `RAV2604` when a step is a compile-time constant equal
to zero, including `by (0)`, `by 2 - 2` and references to zero-valued constants.
A positive step proceeds toward a larger end and a negative step toward a
smaller end. Inclusive ranges compare with `<=` or `>=`, while exclusive ranges
use `<` or `>`.

For `int` and `long`, iteration stops if the next step would exceed the
type’s limits. This also applies after `yield`, `await`, or `continue`.
For example, `2147483646..=2147483647 by 2` visits only `2147483646`.

Range-loop diagnostics identify each invalid shape: a missing end reports
`RAV2602`, a from-end bound reports `RAV2603`, a zero step reports `RAV2604`,
and a `by` clause on a non-range collection reports `RAV2605`.

### Async enumeration

Use `await for` in an async context to enumerate a value that provides
`GetAsyncEnumerator`, `MoveNextAsync`, and `Current`:

```raven
async func process(values: IAsyncEnumerable<int>) -> Task {
    await for value in values {
        Console.WriteLine(value)
    }
}
```

The .NET async pattern applies the same accessibility checks to the
factory, the `Current` getter and `MoveNextAsync()`. The advance method
takes no parameters or type arguments and its result must await to `bool`.

For .NET async enumeration, a callable parameterless `GetAsyncEnumerator()`
that supplies a valid cursor takes precedence over an overload that needs
omitted arguments, regardless of declaration order.
When the selected `GetAsyncEnumerator` has optional parameters, the
implicit call uses their declared defaults just like an explicit call.
For async `yield from`, a forwarded cancellation token replaces the
corresponding argument and leaves the other defaults intact.

## Detailed flow rules

Use `break` and `continue` to control loop execution, optionally targeting an
enclosing labeled loop. See [Jumps and labels](jumps-and-labels.md). Use
[Return and yield](returns-and-yield.md) for callable and iterator exits, and
[Exceptions and structured handling](error-handling.md) for `throw`, `try`, and
typed failures.

Statements after an unconditional transfer are unreachable. Raven reports
`RAV0162` on each unreachable statement so dead paths remain visible.

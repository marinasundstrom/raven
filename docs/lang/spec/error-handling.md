# Exceptions and structured handling

Raven uses exceptions for unexpected failures and `Result<T, E>` or
`Optional<T>` for failures and missing values that are part of an operation's
ordinary outcome.

```raven
func load(input: string) -> Result<Model, ContextError<ParseError>> {
    return parse(input).WithContext("Loading the model")
}
```

When an error value already describes the failure correctly, `WithContext`
adds the operation that was in progress and preserves the original error as
its cause. Use `MapError` when a boundary needs to translate one error model
into another. See [Error propagation and carrier
types](async-and-error-propagation.md) for `Result`, `Optional`, `?`, `?.`, and
exception-capturing `try` expressions.

## Throwing an exception

`throw expression` stops the current path and propagates an exception outward.
On .NET, the operand must be implicitly convertible to `System.Exception`.
An incompatible operand reports `RAV1020`.

```raven
func requireName(name: string?) -> string {
    return name ?? throw ArgumentException("Missing name")
}
```

Raven supports `throw` both as a statement and as an abrupt expression. The
expression form can appear in an `if` or `match` branch, a null-coalescing
operand, or another value position. It does not contribute a type because that
path never completes normally.

A bare `throw` inside a catch body rethrows the currently handled exception,
preserving its identity and original stack. It also works after an `await` in an
async catch body. A newline or statement terminator after `throw` ends the
statement; put an explicit exception operand on the same line.

```raven
try {
    run()
} catch {
    logFailure()
    throw
}
```

A bare throw outside a catch body, inside a nested function, or inside a nested
`finally` block reports `RAV1029`. An inner catch establishes its own current
exception. The expression form always requires an operand.

### Throw rules

* Statement-form `throw` is valid only in a statement context. Using it directly
  in an inline expression context reports `RAV1907`; use the expression form
  there.
* A `use` declaration in a scope is disposed before an exception leaves that
  scope.
* Reserve exceptions for exceptional conditions. Prefer a specific error type
  in `Result<T, E>` when callers are expected to handle the failure routinely.

## Handling exceptions with `try`

A `try` statement protects a block. A `finally` clause runs when control
leaves the statement, even when there are no `catch` clauses.

**.NET only.** Use `catch` clauses to handle exceptions. Native neoCLR
plans to support `try` with `finally` for cleanup, without catch handlers.

```raven
try {
    operation()
} catch FormatException ex {
    Console.WriteLine($"Bad input: {ex.Message}")
} finally {
    cleanup()
}
```

A catch clause may use an exception type pattern and an optional `when` guard:

```raven
try {
    operation()
} catch (Exception ex) when ex.Message != "" {
    Console.WriteLine(ex.Message)
}
```

Catch clauses are considered in source order. The first matching type pattern
whose guard succeeds handles the exception. A bare `catch` is equivalent to
`catch (System.Exception)`. A guard can follow `catch` directly. For example,
`catch when retryAllowed { retry() }` handles the exception only when
`retryAllowed` evaluates to true. If it evaluates to false, handler selection
continues with the next catch clause.

### Try-statement rules

* A `try` statement must contain at least one `catch` or a `finally`; omitting
  both reports `RAV1015`.
* A catch type must be `System.Exception` or a derived type. An incompatible
  type reports `RAV1016`. A conversion operator cannot make a type eligible
  for a catch clause.
* A `when` guard must satisfy the same Boolean condition rules as `if`.
  An incompatible guard reports `RAV1503`. The exception binding is visible
  in that guard and its handler body only.
* Parentheses may group the catch pattern.
* The supported runtime pattern is currently an exception type pattern such as
  `catch FormatException ex`. Richer non-type primary patterns are diagnosed
  until full catch-pattern semantics are available.
* `finally` runs whether the `try` block or a `catch` completes normally or
  leaves through an early control transfer.

## Capturing exceptions as values

Use `try expression` to capture a throwing API as `Result<T, Exception>`, or
`(try expression)?` to capture and immediately propagate the failure through an
enclosing carrier. The complete rules and diagnostics are in [Error propagation
and carrier types](async-and-error-propagation.md#try-expressions).

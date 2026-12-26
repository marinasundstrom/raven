# Statements

Statements execute actions, introduce declarations, or control which code runs.
Unlike expressions, they do not pass a value to a surrounding expression.

```raven
let message = "ready"        // declaration statement
Console.WriteLine(message)   // expression statement
count = count + 1            // assignment statement
```

Newlines normally separate statements. Semicolons are optional, but can
separate several statements on one line. See [Control
flow](control-flow.md#statement-termination) for the complete termination and
line-continuation rules.

## Assignment statements

An assignment replaces or updates the value stored in a writable location:

```raven
count = 1
count += 2
person.Name = "Ada"
values[index] = 42
```

In statement position, assignment syntax produces an assignment statement. The
left side may be an assignable expression—such as a mutable local, property,
field, or element access—or a supported assignment pattern.

Use `_ = expression` to evaluate an expression and discard its result
explicitly:

```raven
_ = trySave()
```

Nullable conditional member assignment is also valid:

```raven
receiver?.Member = value
receiver?.Member += delta
```

Raven evaluates the receiver once and skips the write when it is `null`.

An object initializer can also update a field or property. The update
reads the value on the newly constructed instance and uses the selected
binary operator and result conversion. For example, `Holder { Text += 2 }`
appends `2` to the initial text. In `Holder { Text ??= Make() }`, the
getter runs once. Only a null value causes `Make()` and the setter to run.

Pattern assignments can update several existing locations at once. Their forms
and extraction rules are described under [Matching and
deconstruction](pattern-matching.md#matching-and-deconstruction).

### Null-coalescing assignment

For `ref` and `out` parameters, the null test reads the stored value through the
parameter reference once; it does not dereference the value again. An `out`
parameter must be assigned before this read. The right-hand side is skipped when
the stored value is already non-null.

`location ??= value` assigns only when the current value is `null`. The location
must be writable and have a reference or nullable value type. The right-hand side
must be assignable to that storage type. As with other assignments, the result is
`unit`, not the stored value. A value-returning arrow body such as
`func Value() -> int => cache ??= 42` is therefore invalid, just as an explicit
`return cache ??= 42` is invalid. Assign first and return the stored value separately.

```raven
var cached: string? = null
cached ??= CreateText()
```

The receiver and index arguments are evaluated once, before reading the location.
If the read produces a non-null value, neither the right-hand side nor a property
or indexer setter runs. The null test uses null identity or nullable presence,
not an overloaded equality operator. Read-only storage remains invalid even when
its current value is non-null.

## Expression statements

Most expressions can be used as statements when their value is not needed:

```raven
Console.WriteLine("saved")
service.Refresh()
```

The expression is evaluated for its effects and the statement has type `unit`.
Its value does not become an implicit return value merely because the statement
appears at the end of a function.

A type name such as `Console` or `System.Console` does not produce a value.
Using it alone as an expression statement is a compiler error (`RAV0120`).
It does not trigger the unused-result warning.
Type names remain valid as receivers for static members, as in
`Console.WriteLine("saved")`.

A final non-`unit` expression in a `unit`-returning function is still discarded,
but diagnostic `RAV9034` warns because it can resemble an accidental implicit
result. Use `_ = expression` to make an intentional discard clear, change the
return type when the value should be returned, or configure the analyzer when
that convention is not wanted.

In ordinary statement position the default analyzer also checks a discarded
`System.Result<T, E>` or `System.Optional<T>`. Determine the obligation from
the expression after applying any `?`, `!` or `await`. For example,
`writer.WriteText(text)?` propagates a failure and leaves `unit`, while
`_ = writer.WriteText(text)` explicitly ignores the entire result. Propagating
a `Result<Optional<T>, E>` still leaves an optional value to handle.

## Control-flow statements

`if`, `loop`, `while`, `for`, `match`, and `try` have dedicated statement forms.
They run branches or bodies for their effects instead of contributing a value
to a surrounding expression.

Statement-form `match`, and statement-form `if` with an `else`, can provide an
implicit tail result when they are the final statement of a value-returning
body. Outside that position, Raven warns when statement-form control flow
appears to compute branch values that are discarded:

* `RAV2107` for `match`
* `RAV2108` for `if`
* `RAV2109` for `try`

Add explicit `return` statements when using statement form, or use the
corresponding expression in a value context.

Pattern-binding statements such as `if let`, `while let`, `for let`, and
`let ... else` combine a pattern test with local declarations:

```raven
if let Some(name) = maybeName {
    Console.WriteLine(name)
}

let Some(requiredName) = maybeName else {
    return
}
```

See [Pattern matching](pattern-matching.md) for their binding behavior and
[Control-flow expressions and statements](control-flow-expressions.md) for
branching and loops.

## Lock statements

A `lock` statement prevents multiple threads from executing a protected block
through the same gate at the same time. Use it to synchronize access to shared
mutable state:

```raven
lock gate {
    updateSharedState()
}
```

The gate expression must have a reference type. Raven evaluates it exactly once
and acquires its monitor before entering the body. The monitor is always
released when control leaves the body, including through `return` or an
exception.

Choose a dedicated, privately held reference as the gate so unrelated code
cannot acquire the same monitor accidentally.

On .NET, the statement has the same effect as storing the gate in a hidden
local, calling `System.Threading.Monitor.Enter`, executing the body in a `try`,
and calling `System.Threading.Monitor.Exit` from `finally`.
If the target cannot supply the required acquisition and release operations,
the compiler reports RAVT008 at `lock`.

Named positional declaration patterns may omit `else` when their input type and
components make the match irrefutable. This includes record class/struct bindings
and accessible inherited Deconstruct contracts. Component constraints or runtime
type narrowing require an exiting failure branch; see
[pattern matching](pattern-matching.md#deconstruction-declarations-and-positional-patterns).

# Bindings and control flow

## `let`, `var`, and `const`

| Form | Meaning |
| --- | --- |
| `let name = value` | Bind a name once. The object it refers to can still change. |
| `var name = value` | Allow later assignments to the name. |
| `const name = value` | Require a value known at compile time. |
| `use name = resource` | Dispose of the resource when the scope ends. |

An optional type annotation follows the name, as in `let port: int = 8080`.

## Conditions

An `if` expression takes its value from the selected branch. Only that
branch runs. Include `else` when the expression must produce a value.

```raven
let attempts = 2
let label = if attempts == 0 { "Ready" } else { "Retrying" }
System.Console.WriteLine(label)
```

This prints `Retrying`. When an `if` simply decides whether to run a
statement, the `else` branch is optional. Use [`if let`](fundamental-patterns.md)
to bind a value only when a pattern matches.

## Loops

```raven
var total = 0
for number in [1, 2, 3, 4] {
    if number == 3 {
        continue
    }
    total += number
}
System.Console.WriteLine(total)
```

This prints `7`. `continue` skips the rest of the current iteration.
Replace it with `break` and the loop ends at `3`, leaving a total of `3`.

A `while` loop checks its condition before each iteration. A `loop`
has no condition. Use `break` to leave the loop or `return` to leave
the enclosing function.

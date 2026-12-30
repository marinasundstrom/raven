# Operators and ranges

## Order of operations

Multiplication binds more tightly than addition. For example, `2 + 3 * 4`
is `14` and `(2 + 3) * 4` is `20`.

Read this table from the tightest grouping to the loosest.
Operators on the same row have the same precedence.

| Operation | Common forms |
| --- | --- |
| Call, access, unwrap, propagate | `f()`, `x.y`, `x[i]`, `x!`, `x?` |
| Prefix | `-x`, `!x`, `not x`, `await x` |
| Cast | `(T)x` |
| Multiply and divide | `*`, `/`, `%` |
| Add and subtract | `+`, `-` |
| Range and shift | `..`, `..=`, `<<`, `>>`, `>>>` |
| Type test and conversion | `is`, `as` |
| Compare | `==`, `!=`, `<`, `>`, `<=`, `>=` |
| Bitwise AND and XOR | `&`, `^` |
| Bitwise OR | <code>&#124;</code> |
| Logical AND | `and`, `&&` |
| Logical OR | `or`, <code>&#124;&#124;</code> |
| Null fallback | `??` |
| Assignment | `=`, `+=`, `-=`, `??=` |
| Pipeline | <code>&#124;&gt;</code> |

One useful exception is [propagation](async-and-error-propagation.md).
`await Read()?` means `(await Read())?`. Likewise `try Read()?` means
`(try Read())?`.

## Ranges and indexes

```raven
let values = [10, 20, 30, 40]
System.Console.WriteLine(values[^1])
```

The last element is `40`. Count from the beginning with a zero-based
index or from the end with `^1` for the last element, `^2` for the
one before it, and so on.

| Form | Positions |
| --- | --- |
| `1..3` | 1 and 2, stopping before 3 |
| `1..=3` | 1, 2, and 3, including the end |

Three dots have a different role. In `[0, ...values]` they
[spread the elements](type-system.md#collections) into a new collection.

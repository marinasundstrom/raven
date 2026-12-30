# Pattern matching

## `match`

A `match` checks its input once and takes the first arm whose pattern
and optional `when` condition both succeed.

```raven
let status = 503
let category = match status {
    200 => "success"
    int code when code >= 500 => "server error"
    _ => "other"
}
System.Console.WriteLine(category)
```

This prints `server error`. With `404`, the guard fails and the last
arm supplies `other`. A `match` expression needs an answer for every
possible input.

| Pattern | What it matches |
| --- | --- |
| `200` | A particular value |
| `int code` | An integer, available as `code` inside the arm |
| `.Quoted(let amount)` | A [union case](unions.md) and its payload |
| `[0, ..., 4]` | A sequence starting with zero and ending with four |
| `_` | Any remaining input |

## Conditional binding

Use `if let` to name a value for the successful branch.

```raven
let name: string? = "Ada"
if let text: string = name {
    System.Console.WriteLine(text.Length)
}
```

This prints `3`. If `name` is `null`, the body is skipped.
Use `is` when the test itself is the result you need, as in `name is null`.

See [decisions with patterns](../features/patterns.md) for more examples.

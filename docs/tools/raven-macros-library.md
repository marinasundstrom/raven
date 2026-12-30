# Raven.Macros

Import `Raven.Macros.*` to use the standard macros in a project that
references the package. For example, `query!` selects values from a collection.

```raven
import Raven.Macros.*

let projected = query! {
    from value in [1, 2, 3, 4]
    where value > 2
    select value * 10
}
```

Enumerating `projected` yields `30` and `40`. Use one `from` clause, an
optional `where` filter and one `select` expression.

## Choose a macro

- Use `stopwatch!` to time a block of statements on .NET.
- Use `json!` or `xml!` to create structured data inline.
- Use `#[Error]` to describe an error type.

See [using macros](../lang/features/macros.md) for examples,
[authoring macros](../macro-authoring.md) to create your own, or browse
the [Raven.Macros API](../libraries/raven-macros/).

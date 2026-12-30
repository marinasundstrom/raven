# Raven language features

Choose a guide for the code you are writing. To follow one example from
input to output, start with the [shipping quote](../../raven-in-60-seconds.md).

## Start with the essentials

- [Values, functions, and control flow](values-and-functions.md) introduces
  `let`, `var`, functions, expressions, and loops.
- [Model data with records, unions, and classes](data-modeling.md) explains how
  to choose a type from the meaning of the data.
- [Make decisions with patterns](patterns.md) shows how `match` interprets
  closed states and extracts their data.
- [Handle absence and failure](option-and-result.md) introduces `Optional`,
  `Result`, and `?` propagation.

## Work with the .NET platform

- [Use .NET libraries](dotnet-interop.md) covers imports, framework types,
  packages, and Raven/.NET boundaries.
- [Write asynchronous code](async.md) covers `async`, `await`, tasks, async
  streams, and cancellation.
- [Transform code with macros](macros.md) introduces explicit compile-time
  transformations and when to choose them.

For exact syntax and edge cases, use the [language reference](../spec/index.md).
Complete applications are available in the [workload
guides](../../workloads/index.md).

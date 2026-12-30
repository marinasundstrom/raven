# Raven.Core

The SDK references `Raven.Core` by default. It provides `Optional<T>`
and `Result<T, E>` for operations that may have no answer or may fail.

## Choose what the caller needs

| If the caller needs | Return | Handle |
| --- | --- | --- |
| A value when available | `Optional<T>` | `Some(value)` or `None` |
| A value or a reason for failure | `Result<T, E>` | `Ok(value)` or `Failure(error)` |

For example, use `int.TryParse` when a default is enough and `int.Parse`
when you need the error. These are the default Raven views of the .NET methods.
See [handle absence and failure](../lang/features/option-and-result.md)
to match the cases or propagate a failure.

## Work with other libraries

- [Nullability](../lang/nullability.md) explains when to keep a nullable .NET value.
- [JSON serialization](../compiler/json-serialization.md) shows what the cases look like on the wire.
- Browse the [Raven.Core API](../libraries/raven-core/) for individual types and methods.

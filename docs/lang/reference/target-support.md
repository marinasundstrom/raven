# Raven on .NET and neoCLR

**.NET** is the default target for Raven projects and the Playground.
**neoCLR** is experimental. It has its own runtime and class library.

## Language support

✓ Supported · ✗ Unavailable on this target

| Feature | .NET | neoCLR |
| --- | :---: | :---: |
| [Records and named unions](unions.md) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Structural unions](unions.md#structural-unions) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Pattern matching](fundamental-patterns.md) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Functions and lambdas](functions.md#passing-a-function) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Generic constraints](type-system.md#generic-constraints) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Optional and Result](async-and-error-propagation.md) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Async and await](async-and-error-propagation.md#await-and-try) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Supported">✓</span> |
| [Exception handling with `catch`](../features/async.md#await-in-exception-handlers) | <span role="img" aria-label="Supported">✓</span> | <span role="img" aria-label="Unavailable">✗</span> |
| [`Self` in interfaces](neoclr-features.md#native-self-contracts) | <span role="img" aria-label="Unavailable">✗</span> | <span role="img" aria-label="Supported">✓</span> |
| [Associated types](neoclr-features.md#associated-types) | <span role="img" aria-label="Unavailable">✗</span> | <span role="img" aria-label="Supported">✓</span> |
| [Intersection types](neoclr-features.md#intersection-types) | <span role="img" aria-label="Unavailable">✗</span> | <span role="img" aria-label="Supported">✓</span> |
| [Nominal callable types](neoclr-features.md#nominal-callable-declarations) | <span role="img" aria-label="Unavailable">✗</span> | <span role="img" aria-label="Supported">✓</span> |

## Sharing code across targets

- **Declarations.** Use `namespace Shop` on .NET and `module Shop` on neoCLR.
- **Collections.** Without an expected type, [collection literals](type-system.md#collections)
  give you mutable `List` and `Dictionary` types on .NET. On neoCLR they expose
  the read-only `List` and `Map` interfaces.
- **Type combinations.** Both targets accept `where T: A & B` as a generic
  constraint. Only neoCLR accepts `A & B` as a parameter or return type.
  Both support unions such as `int | string`, with different runtime representations.

See [target platforms](../../tools/target-platforms.md) for setup or
[try Raven on neoCLR](https://marinasundstrom.github.io/neoCLR/raven/).

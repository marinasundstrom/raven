# Language features for neoCLR

**neoCLR only** · The native target is experimental. The SDK and
introductory examples use .NET by default.

## Organizing code

Use a `module` declaration for native neoCLR code where you would use
a `namespace` declaration on .NET. When moving a program, also check
its imports against the libraries available on the target.

## Self and associated types

Use `Self` in an interface when an operation must return or accept the
implementing type. For example, a parser returning `Self` produces the
particular type that implements the parser interface. A `where Self: struct`
constraint limits implementations to value types.

Use an associated type when each implementation chooses a related type,
such as the element type of a collection.

## Intersection types

A parameter of type `A & B` lets you use members of both contracts on
one value. Compare that with a union `A | B`, where you usually
[match the value](../features/patterns.md) to find which case you have.

On .NET you can still express both requirements on a generic parameter
with [generic constraints](type-system.md#generic-constraints).

See [target platforms](../../tools/target-platforms.md) before choosing
a runtime for your application.

## Function types

A nominal callable declaration gives a function signature its own type
identity. Use it when the name should distinguish two operations with
the same arguments and result. Use `where T: func` when a generic
operation requires a native function type.

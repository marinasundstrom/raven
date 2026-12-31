# Language features for neoCLR

**neoCLR only** · The native target is experimental. The SDK and
introductory examples use .NET by default.
[Compare language features on .NET and neoCLR](target-support.md).

## Modules

Use `module Example` in a native project where you would write
`namespace Example` on .NET. Your project selects the [target platform](../../tools/target-platforms.md).
Changing the declaration alone does not switch runtimes.

## Native Self contracts

`Self` in an interface stands for the implementing type. Lowercase
`self` refers to the current value.

```raven
module Example

public interface Cloneable {
    func Clone() -> Self
}

public struct Count : Cloneable {
    func Clone() -> Self => self
}
```

Calling `Clone` on a `Count` returns a `Count`. To restrict an interface
to value types, add `where Self: struct` to its declaration.

## Associated types

An interface can give a name to a type that each implementation chooses.

```raven
module Example

public interface Source {
    type Item
}

public struct Text : Source {
    type Item = string
}
```

Inside `Source`, `Self::Item` refers to that choice. In generic code
with `where T: Source`, use `T::Item`. For `Text`, the type is `string`.
On .NET, express this relationship with a generic parameter such as
`Source<TItem>`.

## Intersection types

A parameter of type `A & B` accepts a value that satisfies both contracts.

```raven
module Example

public interface Named {
    func Name() -> string
}

public interface Counted {
    func Count() -> int
}

public class Inventory {
    func Size(item: Named & Counted) -> int => item.Count()
}
```

Inside `Size`, both `item.Name()` and `item.Count()` are available.
A [union](unions.md) `Named | Counted` accepts either alternative.

On .NET, use a generic parameter with `where T: Named & Counted`.
That [constraint](type-system.md#generic-constraints) requires both
interfaces and is equivalent to `where T: Named, Counted`.

## Nominal callable declarations

A callable declaration gives a function signature its own type identity.
Two declarations can have identical parameters and results and still
distinguish overloads.

```raven
module Example

public type Adder = (left: int, right: int) -> int
```

An assignment such as `let add: Adder = (x, y) => x + y` gives both
lambda parameters the type `int`. Calling `add(6, 7)` returns `13`.

## Structural function category constraints

`where T: func` requires a structural function type. A nominal callable
such as `Adder` does not satisfy this constraint. Ordinary
[function types and lambdas](functions.md#passing-a-function) work on
both targets.

# Names and imports

Use an import to call a member without spelling out its full name.

```raven
import System.Console.*

WriteLine("Ready")
```

Here `WriteLine` means `System.Console.WriteLine`. If two imports provide
the same name, qualify the call with the type you mean. See
[.NET interoperability](../features/dotnet-interop.md) for more examples.

## Names with spaces

Use backticks around the name at both the declaration and the call site.

```raven
func `Calculate total price`(price: int, quantity: int) -> int {
    return price * quantity
}
let result = `Calculate total price`(10, 5)
```

The result is `50`. Spaces inside the backticks are part of the name.

## Keywords as names

Prefix a keyword with `@` when you need to use it as an identifier.
This is useful when a library uses a name that Raven reserves.

```raven
System.Console.WriteLine(@match(42))

class @int {}

func @match(@return: int) -> int {
    let @and = @return
    return @and
}
```

The function's name is `match`. Use `@match` when calling it from Raven.

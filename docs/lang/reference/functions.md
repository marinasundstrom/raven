# Functions and arguments

Use `func` to declare a function. Write the return type after `->`.
A default value lets callers omit an argument.

```raven
func Total(price: int, quantity: int = 1) -> int {
    return price * quantity
}

let single = Total(10)
let pair = Total(10, quantity: 2)
```

Here `single` is `10` and `pair` is `20`. Naming `quantity` makes the
second call easier to read. Use `-> ()` for a function that returns
no useful value.

## Passing a function

A function type lists the parameter types and the result type.
In this example `transform` accepts one integer and returns another.

```raven
func Apply(value: int, transform: (int) -> int) -> int {
    return transform(value)
}

let doubled = Apply(4, x => x * 2)
```

The parameter type tells Raven that `x` is an `int`. The result is `8`.

## Choosing a return type

- Return `Optional<T>` if finding no value is an ordinary outcome.
- Return `Result<T, E>` if the caller needs to know why an operation failed.
- Use [async functions](../features/async.md) for work that callers can await.

See [Option and Result](../features/option-and-result.md) for handling
both outcomes and [calling .NET APIs](../features/dotnet-interop.md) for
methods that write to an `out` argument.

## Calling .NET methods

A method can return one value and write another to an `out` argument.
Declare the output at the call site with `out let`.

```raven
let quotient = System.Math.DivRem(17, 5, out let remainder)
System.Console.WriteLine("$quotient with $remainder left")
```

This prints `3 with 2 left`. Use `out var` if you need to reassign the
output later.

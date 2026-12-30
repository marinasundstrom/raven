# Absence, failure, and propagation

## `Optional` and `Result`

| Type | Success | Other outcome |
| --- | --- | --- |
| `Optional<T>` | `Some(value)` | `None` |
| `Result<T, E>` | `Ok(value)` | `Failure(error)` |

Postfix `?` takes the successful value or returns the other outcome
from the current function. Its return type must support that outcome.

```raven
func Double(value: Result<int, string>) -> Result<int, string> {
    let number = value?
    return Ok(number * 2)
}

let message = match Double(Ok(3)) {
    Ok(let value) => "Value: $value"
    Failure(let error) => error
}
System.Console.WriteLine(message)
```

This prints `Value: 6`. With `Double(Failure("Missing"))`, execution leaves
`Double` at `value?` and the caller receives `Failure("Missing")`.

## Propagation and unwrapping

| Form | Meaning |
| --- | --- |
| `T?` | The type permits `null` |
| `name?.Length` | Read the length if `name` is present |
| `name ?? "Guest"` | Use the fallback for `null` |
| `result?` | Propagate failure to the caller |
| `result!` | Take the value or fail here |
| `name!` on a nullable reference | Suppress the nullability warning without a runtime check |

On .NET, unwrapping an absent nullable value type with `!` throws.
For expected failures, [match the cases](fundamental-patterns.md)
or propagate them. See [nullability](../nullability.md) for .NET boundaries.

## Await and try

`await` waits for an asynchronous result. A trailing `?` applies to the
completed result. `await Read()?` therefore awaits the operation before
propagating any failure in the returned `Result`.

On .NET, `try expression` captures an exception as a failure. Write
`(try await Read())?` to capture an exception from asynchronous work
and propagate it. See [asynchronous code](../features/async.md) for task
and stream examples.

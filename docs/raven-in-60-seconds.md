# Raven in 60 seconds

A parcel needs a positive weight to get a shipping quote. Run this program
to see the price, then try a weight of zero.

<div data-raven-playground="source"></div>

```raven
import System.Console.*

record Shipment(Id: int, Weight: decimal)

union QuoteResult {
    case Quoted(amount: decimal)
    case Rejected(reason: string)
}

func Quote(shipment: Shipment) -> QuoteResult {
    if shipment.Weight <= 0 {
        return .Rejected("Weight must be positive")
    }

    let amount = 12.50m + shipment.Weight * 1.75m
    return .Quoted(amount)
}

let shipment = Shipment(42, 3.5m)

let message = match Quote(shipment) {
    .Quoted(let amount) => "Quote: $amount"
    .Rejected(let reason) => "Cannot quote: $reason"
}

WriteLine(message)
```

With a weight of `3.5m`, the program prints `Quote: 18.625` (or
`Quote: 18,625` if your system uses a decimal comma). Replace `3.5m` with
`0m` and run it again. The message changes to
`Cannot quote: Weight must be positive`.

The union keeps the price in `Quoted` and the explanation in `Rejected`.
The return type lets Raven resolve the short names `.Quoted` and `.Rejected`.
In the `match` expression, `let amount` captures the price only in the arm
where it exists.

## Expected failure is data

Raven uses `Optional<T>` for a value that may be absent and `Result<T, E>` for an
operation that may succeed or fail in an expected way.

```raven
func ParsePort(text: string) -> Result<int, string> {
    return int.Parse(text) match {
        Ok(let port) when port > 0 => Ok(port)
        Ok(_) => Failure("Port must be positive")
        Failure(_) => Failure("Port must be a number")
    }
}
```

Raven projects the known framework method `int.Parse(string)` to a `Result`
whose error channel preserves its framework exception types, so `match` handles
its expected failures directly.
The `try` expression remains available for genuinely throwing APIs, and the
propagation operator `?` can return an error from the current function when no
local handling is needed.

## Keep familiar .NET design where it fits

Two shipments with the same ID and weight compare equal as records.
Use a class for an object with its own identity, such as a service that
tracks shipments. A union describes the different answers that service
can return.

## Continue

- [Install and run Raven](getting-started.md)
- [Choose your learning path](learn.md)
- [Read the full language introduction](introduction.md)
- [Model domains with functions, records, unions, and classes](lang/domain-modeling.md)
- [Look up precise language rules](lang/reference/index.md)

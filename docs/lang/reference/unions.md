# Records and unions

## Records

A record describes a value by its data. A `record class` is a reference
type and a `record struct` is a value type. Both compare their data for
equality.

```raven
record class Point(val X: int, val Y: int)

let start = Point(2, 3)
let end = Point(2, 3)
System.Console.WriteLine(start == end)
```

This prints `True`. Each constructor call creates a separate point,
and the two points have equal coordinates.

## Named unions

A union value represents one case at a time. Each case declares its own
data. When the expected type is known, a leading dot selects a case of
that type.

```raven
union QuoteResult {
    case Quoted(amount: int)
    case Rejected(reason: string)
}

let quote: QuoteResult = .Quoted(25)
let message = match quote {
    .Quoted(let amount) => "Price: $amount"
    .Rejected(let reason) => reason
}
System.Console.WriteLine(message)
```

This prints `Price: 25`. Change the initializer to `.Rejected("Too heavy")`
and it prints `Too heavy`. Each name is available only in the arm that
[matched the case](fundamental-patterns.md).

## Structural unions

Write `int | string` when either type is acceptable and the alternatives
need no separate case names. Both targets support structural unions.
The runtime representation differs between .NET and neoCLR.

See [modeling data](../features/data-modeling.md) for how records and
unions work alongside classes.

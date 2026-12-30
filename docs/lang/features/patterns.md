# Make decisions with patterns

A pattern checks which value you received and lets you name the data
available in that case.

## Interpret every union case

Using the [shipping quote](../../raven-in-60-seconds.md), return a message
for each possible `QuoteResult`. Only a successful quote has an amount.

```raven
func Describe(result: QuoteResult) -> string {
    return match result {
        .Quoted(let amount) => "Quote: $amount"
        .Rejected(let reason) => "Rejected: $reason"
    }
}
```

The bindings exist only in the arm where the pattern succeeds. When the union
gains a case, exhaustiveness checking helps identify decisions that need a new
meaning.

## Match ordinary values

Patterns also work with literals, types, tuples, and fallback cases:

```raven
let category = match statusCode {
    200 => "success"
    404 => "not found"
    int code when code >= 500 => "server error"
    _ => "other"
}
```

`match` reads `statusCode` once. If a `when` guard changes the variable and
then fails, the next arm still tests the original status code.

Use `_` when the remaining values genuinely share one meaning. Avoid a broad
fallback when named cases of nominal unions should force future code changes.

## Match selected positions

The [sequence pattern](../spec/sequence-and-property-patterns.md)
`[0, ..., 4]` checks whether a sequence starts with zero and ends with
four. It checks the length first, so an empty or single-item sequence
fails without an indexer call. The bare `...` skips the middle items.
Use `...let middle` to capture them instead.

## Use patterns to narrow a value

A successful pattern can establish that a nullable value is present or that a
value has a particular runtime type:

```raven
if let name: string = nullableName {
    Console.WriteLine(name.Length)
}
```

Inside the body, `name` is a non-null `string`.

Continue with [absence and failure](option-and-result.md) for the carrier types
most commonly interpreted with patterns.

# Types and collections

Raven infers a type from the initial value. Add a type after the name
when the context matters, for example to choose an array.

```raven
let count = 3
let scores: int[] = [10, 20, 30]
let first = scores[0]
```

Both `count` and `first` are `int`. The first element is `10`.
Use `let` to keep a binding fixed and `var` to assign it again.
A fixed binding can still refer to a mutable collection.

## Collections

On .NET, an item literal without an expected type gives you a `List<T>`.
A key-value literal gives you a `Dictionary<TKey, TValue>`.
On neoCLR the inferred types expose the read-only `List` and `Map` interfaces.

```raven
let scores = [10, 20]
scores.Add(30)
let snapshot: int[] = [...scores, 40]
```

In this .NET example, `...scores` copies the three elements into a new
array. The final `40` belongs only to `snapshot`.

## Nullable types

Use `T?` when a value may be absent. Use `?.` to access a member
when the receiver is present and `??` to supply a fallback.

```raven
let name: string? = null
let length = name?.Length ?? 0
```

Here `length` is `0`. See [nullability and absence](../nullability.md)
for narrowing and when to use `Optional<T>`.

## Choosing a data type

Use a record for data you compare by value. Choose a class when the
identity of an object matters. Use a union when the alternatives carry
different data. A structural union such as `int | string` works on
both targets. Its runtime representation depends on the target.

See [records, unions, and classes](../features/data-modeling.md) and
[pattern matching](../features/patterns.md).

## Generic constraints

A constraint such as `where T: A & B` requires a type argument that
satisfies both constraints. On .NET this is shorthand for `where T: A, B`.
Using `A & B` as the type of a parameter or result is a
[neoCLR-only feature](neoclr-features.md).

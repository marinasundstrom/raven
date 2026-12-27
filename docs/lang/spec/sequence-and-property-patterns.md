# Sequence and property patterns

Sequence patterns match selected elements of a collection. Property patterns
match selected members of an object. Both let code describe the parts it cares
about without unpacking the value step by step.

* `[pattern1, pattern2, …]` — **sequence pattern**. Matches when the scrutinee
  is a sequence-deconstructable, indexable collection and each sequence element
  pattern matches the corresponding element or segment.

  * Sequence patterns are supported for arrays (`T[]`), `string`, and indexable
    collection types. An indexable collection needs public instance getters
    for an `int` property named `Length` or `Count` and an indexer taking
    one `int`. A complete set of members on the input type takes precedence
    over an implemented interface. Within each type, `Length` takes
    precedence over `Count`. An interface can inherit these members from
    different interfaces. For example, `IList<T>` inherits `Count` from
    `ICollection<T>`.
  * The same bracketed shape is also used for collection deconstruction
    assignments and declarations (`[let a, let b] = values`), which support
    arrays, `string`, and indexable collection types.
  * A plain element pattern consumes exactly one element.
  * A fixed-size segment pattern `..N pattern` consumes exactly `N` elements as a
    subsequence.
  * An open rest segment `...pattern` consumes the remaining unmatched
    subsequence and may appear either in the middle of the pattern or at the
    end. A bare `...` is also permitted as a non-capturing rest segment that
    ignores the unmatched subsequence. Likewise, a fixed-size segment may omit
    its designation as `..N` to skip exactly `N` elements without creating a
    binding. At most one open rest segment is permitted.
  * A pattern may contain several fixed-size segments. Each width must
    be a non-negative `int` literal. For example, `..0x2` consumes two
    elements. The total width of all fixed segments and plain elements
    must fit in an `int`. An out-of-range width reports `RAV2001` on
    the element that exceeds the limit.
  * In freestanding and inline sequence
    patterns, captures must use `let`/`var`/`val`; comparisons against existing
    values use `== value`. Type-constrained captures may be
    written as `let x: T` or `T x`. The same rule applies inside segment forms,
    for example `..2 let start` and `...let rest`. Bare `...` and bare `..N`
    are the non-capturing exceptions.
  * If a sequence pattern contains no open rest segment, the input length must
    match the total fixed width exactly.
  * If a sequence pattern contains an open rest segment, the input length must
    be at least the total fixed width of the non-rest elements.
  * Matching checks the length before reading elements. It tests positions
    from left to right and stops at the first mismatch. A discard (`_`), a
    bare fixed segment (`..N`) and a bare rest (`...`) advance the pattern
    without invoking the indexer for the skipped positions. A captured
    segment reads its selected positions in order.
  * For arrays and indexable collections, single-element captures bind the element
    type. Segment captures preserve `List<T>`, `ImmutableList<T>`, and
    `ImmutableArray<T>` when the input has one of those types; other indexable
    collections and arrays produce array slices. Captured segments contain the
    selected elements in order, including an empty collection when an open rest
    segment consumes no elements.
  * When the input is a fixed-length array `T[N]`, captured fixed/rest array
    segments preserve an inferred fixed length when the segment width is
    statically known. For example, `[let a, let b, ...let rest]` against
    `int[4]` binds `rest` as `int[2]`, and `[..2 let head, let tail]` against
    `int[3]` binds `head` as `int[2]`.
  * For `string`, single-element captures bind `char` and segment captures bind
    `string`, even for `..1`.

## Property patterns

Qualified type heads work in control-flow headers, including under `not`:

```raven
if value is not Models.Item { Value: not null } {
    return false
}
```

The member clause belongs to the pattern and the following block is the statement
body. This also applies to qualified generic types such as `Models.Item<int>`.
An empty or identifier-only block after a bare type test remains the statement
body, rather than being consumed as a property pattern.

Use a property pattern when a match depends on named members rather than the
entire object.

## Whole-pattern designations

Sometimes a branch needs both extracted parts and the complete matched value. A
whole-pattern designation gives that complete value a name.

Primary structural patterns may carry an optional trailing designation for the
entire matched value in binding-enabled pattern contexts:

* positional patterns: `(pattern1, pattern2) designation`
* sequence patterns: `[pattern1, ...pattern2] designation`
* member patterns: `.Case(...) designation`
* nominal deconstruction patterns: `Type(...) designation`
* property patterns: `Type { ... } designation`

The trailing designation is introduced only if the full pattern succeeds.
For a property pattern, its inferred type is non-nullable because a successful
match excludes null. This also applies to the empty `{ }` pattern and unwraps
nullable value types for the captured local; the original input keeps its type.
It is not valid in an `expr is pattern` expression. Use a dedicated pattern
statement when the whole matched value must be named.

```raven
if let (2, > 0.5) point = input {
    WriteLine(point)
}

for let Person(1, name, _) person in persons {
    WriteLine(person.Name)
}

match value {
    let Some((x, y)) pair => pair.Value
    _ => 0
}
```

Rules:

* A trailing designation may be written with an explicit binding keyword, such
  as `let point` or `var point` (`val point` is also accepted).
* In constructs that already carry an outer binding keyword (`if let ...`,
  `while let ...`, `for let ...`, `match { let ... => ... }`), the trailing
  designation may omit its own binding keyword and inherits the outer binding mode.
* Without a binding-enabled pattern context, a trailing designation is not part
  of the pattern. In particular, `expr is Type { ... } value` is invalid.
* Writing `_` discards the matched value while still enforcing the pattern.

* `Type { member1: pattern1, member2: pattern2, … }` — **property pattern**.
  Matches when the scrutinee is not `null` and can be treated as `Type`, then
  evaluates each listed member subpattern against the corresponding instance
  member.

  * Each `member: pattern` targets an accessible instance field or readable
    instance property. Member lookup includes inherited members, as for ordinary
    member access. Arrays also support property patterns, including `Length`;
    an inferred pattern uses the non-null array type of the scrutinee.
  * A dotted member path such as `Item.Size: 2` is shorthand for nested
    property patterns such as `Item: { Size: 2 }`. Every intermediate member
    must also be an accessible instance field or readable instance property,
    and a `null` intermediate value fails the pattern. The getter itself must
    be accessible. If `Item` has type `Detail?` and `Detail` is a struct,
    the pattern looks up `Size` on the unwrapped `Detail` value.
  * Distinct dotted paths may share a prefix (`Item.Size` and `Item.Name`).
    Repeating the same complete path is diagnosed as a duplicate.
  * Nested patterns are type-checked against the member’s type.
  * Member subpatterns are evaluated left-to-right; bindings from earlier entries
    are in scope for later ones.
  * The empty pattern `Type { }` matches any non-`null` value that can be treated
    as `Type`.

* `Type { … } designation` — **property pattern with designation**. Like
  `Type { … }`, but also introduces a designation for the matched receiver in a
  binding-enabled pattern context.

  * The designation may use an explicit binding keyword (`let`, `var`, or
    `val`), or inherit the binding mode from an outer construct such as
    `if let` / `while let` / `for let` / an outer match-arm binding keyword.
  * Writing `var p` produces a mutable binding. Omitting a binding keyword
    requires an outer binding mode.
  * The designation is introduced only if the entire property pattern succeeds.
  * Writing `_` discards the receiver value while still enforcing the pattern.

* `{ member1: pattern1, member2: pattern2, … }` — **inferred property pattern**.
  Like `Type { … }`, but the receiver type is inferred from the scrutinee’s static
  type.

  * If the receiver type cannot be inferred, the pattern is invalid and requires
    an explicit type.
  * `{ }` acts as a non-null test.

* `{ … } designation` — **inferred property pattern with designation**.

  * The designation may use an explicit binding keyword (`let`, `var`, or
    `val`), or inherit the binding mode from an outer construct.
  * Writing `var p` produces a mutable binding.
  * The form is invalid in an `is` expression; use `if let { ... } name = expr`
    or another dedicated pattern-binding construct to bind the receiver.

A sequence pattern uses the element type for nested patterns. Given a `List<Dictionary<string, string>>`, `[["number": let number], ...]` binds a string from the first item. The arm fails on an empty list or a missing key.

On neoCLR, `[1, ...let middle, 9]` against a `System.Collections.Sequence<int>`
containing 1, 4, 5 and 9 binds `middle` to a fresh `int[]` containing 4 and 5.
Against 1 and 9, it binds an empty array. Capturing from a sequence of reference
types preserves the identity of each element. A captured array can itself be
matched with another sequence pattern. A bare rest skips the copy.

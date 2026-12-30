# Collection expressions

Collection expressions create arrays, lists, dictionaries, spans, and other
collection types with a compact bracket syntax.

```raven
let numbers = [1, 2, 3]
let names: List<string> = ["Ada", "Lin", "Grace"]
let scores = ["Ada": 10, "Lin": 12]
```

Elements are evaluated from left to right. A trailing comma is allowed, and
elements can be separated by commas, semicolons, or newlines:

```raven
let colors = [
    "red"
    "green"
    "blue"
]
```

## Arrays with a runtime length

Construct an array type with a count to allocate default-initialized storage:

```raven
let values = int[](10)
let tokens = Token[](count)
let references = object?[](count: 10)
let rows = int[][](3)
let entries = (string?, int)[](3)
```

The count is evaluated once and must be implicitly convertible to `int`. Zero
creates an empty array. Negative constants are diagnosed; negative runtime
counts throw `OverflowException` on .NET. This form allocates a rank-one array;
`T[][](count)` allocates only the outer array, leaving inner arrays null.
Tuple element types use the same form, including named and nested tuple types.
For example, `(name: string?, value: int)[](count)` allocates tuple storage;
the parenthesized part is a type, not a tuple value being indexed.

Elements receive their runtime default values, without invoking element
constructors: zero for numeric values, default storage for structs, and null for
references. As with .NET array allocation, writing a non-nullable reference
element type does not initialize those references. Fill the elements before
reading them as non-null values, or use a nullable element type when null is an
intended element value. A constant count retains fixed-size type information (`int[](10)` has type
`int[10]`); a runtime count produces `T[]`. Both use the same array storage.
Array literals and comprehensions remain available for initialized contents.

## Contextual types and defaults

An expected collection type determines the representation of `[...]`. Without
one, the .NET target infers `List<T>` for item literals and `Dictionary<K, V>` for
key/value literals. These inferred types expose mutation operations. A `let`
binding prevents reassignment of the variable, not mutation of the collection.

```raven
let values = [1, 2, 3]         // List<int>
values.Add(4)
let byName = ["Ada": 10]       // Dictionary<string, int>
let array: int[] = [1, 2, 3]
let immutable: ImmutableList<int> = [1, 2, 3]
let explicitArray = [|1, 2, 3|] // int[3]
```

The same rules apply to spreads, ranges, comprehensions and separators. Empty
`[]` still requires an expected type because it supplies no element type.

There is no special `![...]` collection form. `!` is ordinary logical negation,
so applying it to a list or dictionary reports the unsupported-operator diagnostic.
Named macro forms such as `name![...]` remain a separate syntax concern.

### neoCLR defaults and current runtime gaps

The neoCLR target selects the readonly `System.Collections.List<T>` and
`System.Collections.Map<K,V>` interface contracts, with `ArrayList<T>` and
`HashMap<K,V>` construction providers. Readonly access does not imply immutable
backing storage; existing mutable implementations may provide storage.

For example, neoCLR infers `Map<string, int>` for this literal.

```raven
let scores = ["Ada": 10, "Lin": 12]
```

With a compatible neoCLR library, inferred string maps use the same checked
`HashMap` constructor as an explicit `Map<string, V>` or `MutableMap<string, V>`
target. Keys use ordinal string comparison. Each key and value is evaluated
once in source order before construction rejects any duplicate keys.
This path supports individual entries and single-entry spreads. Whole-map
spreads and comprehensions remain unsupported. Empty `[]` needs a target.

Other inferred collections require an accessible parameterless constructor
and an accessible instance `Add`. In particular, maps with non-string keys
can still fail when the provider requires an explicit comparer. Raven
reports a diagnostic at the literal if the required construction contract
is missing. It never substitutes a .NET collection.

## Collection-builder factories

A target collection type marked with the framework `CollectionBuilderAttribute`
can supply a static factory accepting `ReadOnlySpan<T>`. Raven converts the
literal elements to `T` and supplies one span argument; the factory parameter
does not need a `params` annotation. Empty literals supply an empty span.
Incompatible element types remain errors. This also applies when a method's
parameter supplies the collection target type. Spreads are collected into the
same span argument, including when `T` is a source-declared class or interface.
An explicitly supplied span is a normal argument even when the factory parameter
is marked `params`; it is not expanded into individual elements.

On .NET, a `params` parameter whose type uses a collection builder also
accepts individual arguments and spreads. For example, with
`params items: ImmutableArray<object>`, the call `Collect(1, ...more)`
places `1` first, followed by each item in `more`. Passing an existing
`ImmutableArray<object>` as the sole argument uses the normal parameter
form.

This framework interop path is validated on .NET. Other targets require the
corresponding metadata, collection and span contracts; the annotation alone does
not establish runtime support.

## Spreading existing collections

Prefix an element with `...` to enumerate another collection and insert all of
its values at that position:

```raven
let middle = [2, 3, 4]
let combined = [1, ...middle, 5]
let array = [|0, ...middle, 6|]
```

The spread source must implement `System.Collections.IEnumerable`, either
directly or through a generic interface such as `IEnumerable<T>`. Its elements
must be convertible to the destination element type. A source that is not
enumerable reports `RAV2022`. When a source implements `IEnumerable<T>`,
the spread contributes `T` to element inference. For example, spreading a
`Container<string>` that implements `IEnumerable<int>` contributes `int`.

A type parameter constrained to `IEnumerable<T>` also contributes `T`.
When only non-generic `IEnumerable` is available, the element type is
`object`, even if the container itself has a type argument. Comprehensions
use the same rule for the iteration variable.

```raven
func copy<T, TSource>(items: TSource) -> T[]
    where TSource: System.Collections.Generic.IEnumerable<T> {
    return [|...items|]
}
```

Elements and spread sources are evaluated once, from left to right. In
`[first(), ...read(), last()]`, the spread contributes the values it reads
before `last()` runs. If two calls to `read()` return the same mutable array,
each spread copies the values present at that point.

Spreading an array copies its elements into the destination collection. A lone
array spread does not alias the source array, including when the expected type
is `IEnumerable<T>`. The source expression is evaluated once. Copying is shallow:
reference-valued elements retain their identity.

A bare range element expands in the same way:

```raven
let inclusive = [1..=3]       // 1, 2, 3
let halfOpen = [1..4]       // 1, 2, 3
let surrounded = [0, 1..=3, 4]
```

Here `..=` includes the upper bound and `..` excludes it. The range contributes
its values rather than a single `System.Range` object.

## Collection comprehensions

A comprehension produces one collection element for each value from a source:

```raven
let squares = [for n in numbers => n * n]
let evenSquares = [for n in numbers if n % 2 == 0 => n * n]
let rangeSquares = [for n in 1..=10 => n * n]
```

The optional `if` filters values before the selector runs. The source may be a
range or any value accepted by `for`. The iteration variable is in scope in
the filter and selectors, including both the key and value of a dictionary
entry. It shadows an outer local of the same name only within that scope.
For example, `x` and `extra` refer to distinct locals in
`[for x in values if x < extra => x: extra - x]`.

The iteration target can be a pattern:

```raven
let entries = [(1, "Ada"), (2, "Bob")]
let selected = [for let (2, name) in entries => name]
```

Pattern targets follow the same rules as pattern-targeted `for` statements.
Elements that do not match are skipped. The filter runs only after the pattern
has matched, and the outer `let`, `val`, or `var` supplies the binding mode for
otherwise bare captures.

Comprehensions are implemented as collection-building loops and use the same
target typing and element conversions as ordinary collection elements.

## Dictionary expressions

Write `key: value` to create a dictionary entry. Both expressions are
required, including in `...key: value` and comprehension selectors.
A missing key or value produces `RAV1000` (expression expected).
Use `Dictionary<int, int>()` for an empty .NET dictionary. The syntax
`[:]` leaves both expressions missing.

```raven
let byName = ["Ada": 10, "Lin": 12]
```

Without an expected type, the .NET target produces `Dictionary<TKey, TValue>`.
Duplicate keys fail during construction with `ArgumentException`; insertion does
not silently replace an earlier entry. Explicit immutable target types remain
available.

Dictionary expressions support spreads and comprehensions:

```raven
let more = ["Grace": 14]
let merged = [..."Ada": 10, ...more, "Lin": 12]

let lengths = [for key in [|"a", "bb"|] => key: key.Length]
let doubled = [for let (key, value) in [("a", 1), ("b", 2)] =>
    key: value * 2]
```

`...key: value` inserts one entry in spread position. A dictionary spread must
provide values compatible with
`IEnumerable<KeyValuePair<TKey, TValue>>` after key and value conversions.

A generic source can supply this contract through a type parameter constraint.
The same requirement applies to inferred and explicitly typed dictionaries.

```raven
import System.Collections.Generic.*

func withFirst<TSource>(items: TSource) -> Dictionary<string, int>
    where TSource: IEnumerable<KeyValuePair<string, int>> {
    return ["first": 2, ...items]
}
```

If any element has dictionary shape, the whole expression is dictionary-shaped.
It cannot mix dictionary entries with positional elements, range elements, or a
comprehension that produces only values.

## Target typing

The surrounding context can determine both the collection type and its element
type:

```raven
let numbers: int[] = [1, 2, 3]
let names: List<string> = ["Ada", "Lin"]
let lookup: IReadOnlyDictionary<string, int> = ["a": 1, "b": 2]
let span: System.Span<int> = [1, 2, 3]
let readOnly: System.ReadOnlySpan<int> = [1, 2, 3]
```

On neoCLR a target of `System.Collections.Map<string, V>` or
`MutableMap<string, V>` accepts `["name": value]` entries and `[]`.
Entries use ordinal string equality. Keys and values evaluate in source
order before the map checks for duplicate keys. To use a different comparer,
construct the map explicitly. Supplying a comparer in a collection expression
is a possible future extension.

### Array targets

For a target `T[]`, Raven allocates a one-dimensional array and converts every
element to `T`. A spread must enumerate values convertible to `T`.

For a fixed-length target `T[N]`, Raven checks the element count whenever it can
prove it statically. Ordinary elements contribute one item, and a spread from a
fixed-length `T[M]` contributes `M`. A proven mismatch is a compile-time error.

For both inferred arrays and explicit array targets, a statically known
length greater than 2,147,483,647 produces `RAV0385`. For example,
`[|0..=2147483647|]` has one element too many because the range includes
both endpoints. The compiler counts these elements without allocating the
array. Runtime allocation limits can be lower.

Multidimensional arrays such as `T[,]` are not created by collection-expression
syntax. Create them through a runtime API or another existing value, then use
normal indexing and assignment.

Span targets use array-backed storage, so the resulting `Span<T>` or
`ReadOnlySpan<T>` remains valid for its normal scope. Both ordinary and spread
elements are supported.

### Collection targets

For construction through `Add`, the concrete target needs an accessible
parameterless constructor and an accessible instance `Add` method. Raven
constructs the target and calls `Add` for each element. The selected
method's parameter type determines element conversions. Inaccessible
overloads do not supply a contextual type.

A dictionary constructed this way requires an accessible
`Add(key, value)` method. Keys and values are converted to its two parameter
types. Collection builders and array conversions use their own construction
rules.

**.NET only.** An `ImmutableDictionary<TKey, TValue>` literal uses
`ImmutableDictionary.CreateRange` after collecting the entries. It does
not need a public constructor on the immutable type.

### Inference without a target

Without an expected type, Raven finds the best common element type. Spreads and
ranges contribute their element types. Numeric conversions can produce a common
type:

```raven
let values = [1, 2.0] // List<double>
```

Inference does not fall back to `object`, `System.ValueType`, or an interface
merely to make unrelated elements fit. Supply an explicit target when that
heterogeneous shape is intentional:

```raven
let values: object[] = [1, true]
```

Dictionary expressions infer key and value types separately.

Collection element types also participate in generic method inference before
overload resolution supplies a final collection target. For example,
`Task.WhenAll([Task.FromResult(1)])` infers the result type `int` instead of
first widening the element to the non-generic `Task` type.

An empty collection expression has no element type to infer and therefore
requires a target:

```raven
let names: string[] = []
let queue: Queue<int> = []
let span: System.Span<byte> = []
```

With a target, Raven creates the corresponding empty array, initialized
collection, or empty span.

An `if` expression can obtain this target from its other branch when no
surrounding target is available. This works in either branch order, including
an empty collection as the final expression of a branch block:

```raven
func Select(flag: bool, values: int[]) -> int[] {
    let selected = if flag { values } else { [] }
    return selected
}
```

Only the selected branch executes. Two empty branches still need an external
target; neither supplies an independently known collection type. An explicit
surrounding target takes precedence. This does not change the default collection
kind for nonempty literals without a target.

## Element access

Use brackets after a collection value to read an element through its array or
indexer behavior:

```raven
let values = [1, 42, 3]
let answer = values[1]
```

Index and range access are described under [Index, range, and bitwise
operators](operators.md).

### Empty arrays on different targets

For an empty expression targeting an array or `IEnumerable<T>`, emission may use
the target library's public, unconstrained `System.Array.Empty<T>()` factory. When
that factory is unavailable, Raven allocates a zero-length array instead. The
expression does not require the host framework's API or guarantee shared identity.

## Related Raven.Core operations

Collection construction syntax is independent of the
[mutable collection extensions](../../collection-entries.md): dictionary `Entry`
and set `GetOrInsert` are ordinary library methods with explicit lifetime and
callback contracts, not changes to collection-expression lowering.

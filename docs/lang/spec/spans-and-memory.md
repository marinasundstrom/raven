# Spans and stack allocation

Spans are specialized, allocation-free views over contiguous memory.
`System.Span<T>` provides mutable access, while
`System.ReadOnlySpan<T>` provides read-only access. Both support indexed reads,
slicing, and `for` iteration; read-only span indexers are not settable.

Range indexing on .NET spans returns another view over the same storage:

```raven
let values: System.ReadOnlySpan<int> = [10, 20, 30, 40]
let middle = values[1..^1] // view of 20, 30
```

Open-ended, inclusive and from-end bounds use the ordinary range rules. The
receiver and range are evaluated once, and invalid bounds throw
`ArgumentOutOfRangeException`. Slicing does not copy the elements. This describes
the .NET span representation; other targets need their own runtime slicing
contract.

The following implicit conversions are available:

* a single-dimensional `T[]` to `Span<T>` or `ReadOnlySpan<T>`;
* `Span<T>` to `ReadOnlySpan<T>`;
* `string` to `ReadOnlySpan<char>`;
* an array, `Span<T>`, or `ReadOnlySpan<T>` to `ReadOnlySpan<U>` when the
  element reference conversion from `T` to `U` is covariant.

For covariance, a type parameter must be known to represent a reference
type. For example, `T[]` can convert to `ReadOnlySpan<object>` when `T`
has a class constraint such as `where T: Root` for a class `Root`. An
unconstrained `T` could represent a value type, so the conversion is
unavailable. The same-element conversions above require no such constraint.

Span conversions participate in generic type inference and overload resolution.
When neither target exactly matches the source expression, a span conversion is
preferred over a non-span conversion. Between equivalent mutable and read-only
span targets, `ReadOnlySpan<T>` is preferred.

Collection expressions can directly target either span type:

```raven
let values: System.ReadOnlySpan<int> = [1, 2, 3]
```

`stackalloc T[count]` reserves contiguous storage in the current stack frame.
It naturally produces `Span<T>` and can be explicitly targeted to
`ReadOnlySpan<T>`:

```raven
let buffer = stackalloc byte[256]
let readOnly: System.ReadOnlySpan<byte> = stackalloc byte[16]
```

Stack-allocated storage cannot escape the declaring function. The restriction
follows pointer, span, and read-only-span locals and aliases backed by the
allocation.

`System.Memory<T>` and `System.ReadOnlyMemory<T>` retain their normal .NET
conversion behavior. Their `Span` properties interoperate with the same indexed
and iterative span operations.

See [Ref structs and ref safety](ref-structs-and-ref-safety.md) for the lifetime
rules shared by spans and other ref-like values. Pointer-targeted stack
allocation is covered by
[Unsafe code and interoperability](unsafe-code-and-interop.md#stack-allocation).

Slicing preserves the source's lifetime restrictions as well as its storage. A
slice of stack-allocated memory cannot escape the method, and a slice of a scoped
parameter cannot be returned. A slice of an ordinary unscoped span parameter may
be returned.

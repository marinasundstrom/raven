# Return and yield

Use `return` to finish a function and optionally provide its result. Use
`yield` to produce a sequence lazily, one element at a time.

## Returning from a callable

`return` exits the enclosing function, lambda, or property accessor. A callable
that returns `unit` may omit the value; `return` and `return ()` are equivalent.

```raven
func compare(a: int, b: int) -> int {
    if a > b {
        return -1
    }

    return a + b
}

func log(message: string) {
    Console.WriteLine(message)
    return
}
```

Every returned value must be implicitly convertible to the callable's declared
return type. Property accessors follow the same rule using the property's type.
This includes implicit constant conversions: a function returning `byte` may
return the `int` constant `255`, but cannot implicitly return `256`, `-1`, or an
ordinary `int` variable. Expression-bodied callables follow the same rule.

Raven also supports `return` as an abrupt expression. This makes early exit
available inside `if` and `match` branches, null-coalescing expressions, and
other value positions:

```raven
func length(name: string?) -> Result<int, string> {
    let required = name ?? return Failure("Missing name")
    return Ok(required.Length)
}

let result = if ready value else return fallback
```

The returning path never produces a value for its surrounding expression, so
it does not affect the type chosen for the remaining paths. Braces do not
change this behavior:

```raven
let result = if ready value else { return fallback }
```

When a callable ends with a `match`, an arm that returns from both
branches of an `if` or `if let` contributes no value to the match.
The compiler checks each explicit return against the callable's result type.

### Return rules

* A return value must be assignable to the enclosing callable's return type.
* A return without a value has the `unit` value.
* Statement-form `return` cannot be used directly in an inline expression
  context; doing so reports `RAV1900`. Use the expression form there.
* Return-type inference considers explicit returns and the outer tail
  expression. A tail expression nested in a statement block is not an implicit
  return from the enclosing callable.
* In a `unit`-returning callable, a non-`unit` outer tail value is discarded and
  reports `RAV9034`. Assign it to `_` when the discard is intentional, or
  change the return type when it is meant to be the result.

## Producing an iterator

A callable containing `yield` produces a lazily evaluated sequence. A
`yield` inside a nested function belongs to that function alone.

A final `match` can contain the first `yield` in the iterator. Both
`match choice { … }` and `choice match { … }` publish elements from the
selected arm. The arm does not have to return the sequence itself.

Declaring a sequence return type alone does not make a callable an iterator.
For example, a function returning `IEnumerable<int>` without a `yield` must
return a sequence. A bare `return` in `input ?? return` follows the same
value requirement as a standalone `return` in that function.

Choose a standard .NET iterator return type according to how the sequence is consumed.

* `IEnumerable<T>` or `IEnumerator<T>` for synchronous iteration
* `IEnumerable` or `IEnumerator` for synchronous iteration with `object` elements
* `IAsyncEnumerable<T>` or `IAsyncEnumerator<T>` for asynchronous iteration

The async interfaces are top-level types in `System.Collections.Generic`.
A nested type with the same name does not qualify as an async iterator
return type.

`yield value` publishes the next element, suspends execution, and resumes
immediately after the yield when the consumer asks for another element.

```raven
func numbers(max: int) -> IEnumerable<int> {
    var current = 0
    while current < max {
        yield current
        current += 1
    }
}
```

A direct `yield` uses the iterator's element type as the expected type of its
operand. The value must convert implicitly to that type. For example, an
iterator of `byte` accepts `yield 255` but rejects `yield 256` and an arbitrary
`int` variable. An iterator of `int[]` accepts `yield [1, 2]` as one array.
For `yield from`, the source sequence's element type must convert implicitly
to the iterator's element type. In an expression position, a yield evaluates
to `unit` when execution resumes.

Bare `return` completes the iterator without producing another element. It is
valid in statement or expression position; as an expression, it never resumes
and therefore does not affect the surrounding type. An iterator cannot return
a value: use `yield value` to produce an element.

```raven
let item = match next() {
    Some(let item) => item
    None => return
}
```

Raven does not support the C#-style `yield return value` or `yield break`
forms. `yield` is exclusively for producing an element; `return` is exclusively
for completing the iterator.

An unannotated function expression containing `yield` infers
`IEnumerable<T>`. An async function expression containing `yield` infers
`IAsyncEnumerable<T>`.

## Delegating with `yield from`

`yield from source` enumerates `source` and publishes each element through the
current iterator. It is valid both as a statement and as an expression. The
expression evaluates to `unit` after the delegated sequence completes.

```raven
func FirstGenerator() -> IEnumerable<int> {
    yield 42
    yield from SecondGenerator()
}

func SecondGenerator() -> IEnumerable<int> {
    yield 1
    yield 2
    yield 3
}
```

Synchronous delegation has the semantics of `for item in source { yield item }`.
The source is evaluated once when execution reaches the delegation; enumeration
is lazy and resumes only when the consumer requests another element. Each source
element must be implicitly convertible to the enclosing iterator's element type.
An empty source produces no elements, and execution continues after delegation.
`from` is contextual immediately after `yield`.

Inside an async iterator, an asynchronously enumerable source uses asynchronous
enumeration; a synchronously enumerable source uses synchronous enumeration.
When both protocols are available, the asynchronous protocol takes precedence.
A synchronous iterator cannot delegate to an asynchronous source.

Iterator lifecycle behavior follows C# iterator and async-iterator semantics:
normal completion, exceptions, and early consumer disposal all run the active
enumerator's cleanup. Async cleanup is awaited, including when the consumer
calls `DisposeAsync` while suspended at a yield. Cleanup does not run merely
because an element was yielded. Delegation does not buffer the sequence or block
on asynchronous operations.

Async delegation forwards the enclosing iterator's effective
`[EnumeratorCancellation]` token to the delegated `GetAsyncEnumerator` when that
protocol accepts a token. This includes the combined token described below.
Without a marked parameter, the existing iterator cancellation policy applies:
no consumer token is implicitly captured. Cancellation remains cooperative;
delegation does not insert cancellation checks between synchronous elements.

## Cancellation in async iterators

An async iterator may receive the cancellation token passed by its consumer to
`GetAsyncEnumerator`. Mark the intended `CancellationToken` parameter with
`[EnumeratorCancellation]`:

```raven
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*
import System.Threading.Tasks.*

async func numbers(
    [EnumeratorCancellation] cancellationToken: CancellationToken
) -> IAsyncEnumerable<int> {
    yield 1
    await Task.Delay(1000, cancellationToken)
    yield 2
}
```

Without the attribute, the token supplied during enumeration is ignored and
Raven warns when no `CancellationToken` parameter is marked.

With the attribute, Raven uses the other token if one token is default.
When both are equal, Raven preserves the original token. For distinct
non-default tokens, Raven links them so cancellation from either source
is observed.

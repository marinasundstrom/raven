# Functions

Functions define reusable operations. They can accept parameters, return values,
and be declared at namespace scope, as members of types, or locally inside
another function.

Functions are also first-class values in Raven. They can be assigned to
variables, passed to other functions, and returned as values. On .NET, compatible
function values can also be converted to delegate types. neoCLR represents
function values through its structural callable types.

```raven
func add(a: int, b: int) -> int {
    a + b
}

let result = add(2, 3)
```

A named `func` declaration may be:

* a **top-level function** at namespace scope
* a **method** when declared as a member of a type
* a **local function** when declared inside another body

Top-level functions are implicitly static. Methods follow the usual instance and
static member rules.

See [Top-level code and entry points](top-level-code-and-entry-points.md) for
namespace-level code and entry points, [Classes and members](classes-and-members.md)
for method-specific member rules, and [Async functions](async-functions.md) for
asynchronous functions.

## Function bodies and return values

Functions can use a block body:

```raven
func add(a: int, b: int) -> int {
    a + b
}
```

The final expression of the block provides the function's result. An explicit
`return` can be used when returning earlier:

```raven
func absolute(value: int) -> int {
    if value < 0 {
        return -value
    }

    value
}
```

Functions may also use an expression body with `=>`:

```raven
func add(a: int, b: int) -> int => a + b
```

The return type is written after `->`. Returned expressions must be convertible
to the declared return type.

## Parameters

Parameters normally use the `name: Type` syntax:

```raven
func greet(name: string) {
    Console.WriteLine("Hello, ${name}")
}
```

When an implementation intentionally does not use a parameter, its name may be
replaced with the discard `_`:

```raven
func Handle(_: Request) {
    Console.WriteLine("Request received")
}
```

The discarded parameter remains part of the function signature but does not
introduce a name in the body.

Parameter types and `ref`/`out` modifiers participate in overload resolution.
An `out` parameter must be assigned on every normal method exit. Evaluating a
return expression happens before this check: a direct call that forwards the
parameter as `out` assigns it when that call returns normally. A call only on the
right side of `&&` or `||` guarantees assignment only if it must execute, as in
`true && TryRead(out value)` or `false || TryRead(out value)`.
A forwarding call on the left side does guarantee assignment on normal completion,
including when the complete boolean expression is returned.
Inside a conditional or loop, assignment follows the executed path. For
`flag && TryRead(out value)`, the true branch can rely on `value` being
assigned. For `flag || TryRead(out value)`, the false branch has that guarantee.
A selected match arm inherits assignments guaranteed by its successful guard.
Other arms cannot assume the guard ran. A `for` loop evaluates its collection
even when the body never runs. Assignments from that evaluation carry past the
loop. A loop exit via `break` contributes its own assignment state.

`val` and `var` binding keywords are not used on ordinary function parameters.
Primary-constructor parameter promotion is the exception, where `val` and `var`
declare promoted members.

### Destructuring parameters

Named functions and methods with bodies also accept tuple, sequence, nominal,
and property deconstruction patterns on by-value parameters:

```raven
func sum((x, y): (int, int)) -> int => x + y
func sum([x, y]: int[2]) -> int => x + y
func count([..items]: int[]) -> int => items.Length
func name(Person(let name)) -> string => name
func sum({ x: let x, y: let y }: Point) -> int => x + y
```

#### Choosing a deconstruction form

A nominal pattern names the type being deconstructed. On a named function or
method, that type also supplies the incoming parameter type when the annotation
is omitted:

```raven
import System.*

record SubmitOrder(OrderId: Guid)

func orderId(SubmitOrder(let id)) -> Guid => id

let id = orderId(SubmitOrder(Guid.NewGuid()))
```

`SubmitOrder(let id): SubmitOrder` is valid but repeats the same type. Qualified
names and explicit generic arguments work too, for example
`Messages.SubmitOrder(let id)` and `Box<int>(let value)`. The type must resolve
from the declaration; it is not inferred from callers.

A positional pattern can instead take its type from the annotation:

```raven
func orderId((let id): SubmitOrder) -> Guid => id
```

Here `(let id)` deconstructs the single component; `id` is a `Guid`, not the
whole record. Both declarations accept one `SubmitOrder` argument. To retain
the whole record without deconstructing it, use `order: SubmitOrder`.
The same parameter forms can be used in an `async func` beside ordinary
service parameters.

Tuple, sequence, and property patterns do not name an input type themselves,
so named declarations still need their annotation. Lambdas can obtain the input
type from a compatible delegate or call context, as shown under
[function-expression destructuring](#destructuring-parameters-1).
An explicit annotation remains authoritative: `SubmitOrder(let id): object`
does not narrow the incoming contract to `SubmitOrder` and is rejected because
other objects would not match.

Parameter deconstruction consumes one argument and makes its components
available as immutable local bindings at the start of the body. It does not
perform conditional matching at the call site. Binding names must be unique across the parameter list. They are not
named-argument labels and do not participate in overload identity. The incoming
parameter has a generated metadata name; extracted bindings are locals, not
additional parameters.

Patterns must cover every value of the input type. `RAV1618` diagnoses a
refutable pattern, including an uncovered nested pattern. For example,
`[head, ..tail]: int[]` is rejected because the input can be empty; the same
pattern on `int[2]` is total. Bind the complete input and handle conditional
extraction in the body instead.

This support applies to block and expression bodies, including local functions.
By-reference patterns and patterns on declarations without bodies currently
report `RAV1619`. Constructor parameters retain their existing syntax.
Nominal patterns call the type's `Deconstruct` method. They also work in short
lambdas: `people.Select(Person(let name) => name)`. A nominal head does not make
a parameter refutable by itself; its resolved input type and nested patterns
must cover every possible argument. Forms whose extraction is not yet supported
report `RAV1619` separately from coverage errors.

Property deconstruction reads the named instance properties or fields, with each
listed member evaluated once in source order. Member names and local binding
names are distinct: `{ x: let horizontal }` reads `x` and declares `horizontal`.
Use the explicit member-and-pattern form; `{ x, y }` shorthand is not part of
this change. Nested patterns use the same coverage checks, and getter exceptions
propagate normally. Parenthesized lambdas also accept property parameters:
`points.Select(({ x: let x }) => x)`.

Caller-facing signatures show the binding pattern alongside the input type,
including for referenced assemblies. `PatternParameterAttribute` preserves the
pattern for importing tools. This does not make individual binding names valid
named-argument labels: `sum((1, 2))` still passes one tuple argument.

### Default arguments

Parameters can provide default values:

```raven
func greet(name: string, punctuation: string = "!") {
    Console.WriteLine("Hello, ${name}${punctuation}")
}

greet("Raven")
greet("Raven", "!!!")
```

A parameter with a default value is optional at the call site. Optional
parameters must appear after required parameters. A final variadic parameter
(`params values: int[]` or `values: int[] ...`) may follow optional parameters;
omitting it supplies an empty parameter collection.

Lambda parameters follow the same rules for default expressions as named
functions. For example, `(age: int = 20 + 1) => age` declares a default of
`21`. A nonconstant default reports RAV0318 and an incompatible constant
reports RAV0319. The callable type at an invocation determines which
arguments may be omitted.

Default expressions must be compile-time constants and must be implicitly
convertible to the parameter type. This includes literals such as numbers,
strings, and `null`, parenthesized literals, and unary `+` or `-` applied to
numeric literals. An explicit cast of an integral constant to an enum is
also valid, for example `mode: Mode = (Mode)0`. The conversion uses the
range of the enum’s underlying integer type. For a byte-backed enum,
`(Mode)256` reports RAV0374 and `unchecked((Mode)256)` wraps to zero.

As a deliberately narrow union exception, an `Optional<T>`
parameter may default to `.None`:

```raven
func find(name: string, fallback: Optional<int> = .None) -> Optional<int> {
    // ...
}
```

Raven records this default with Raven-specific parameter metadata so callers
compiled from another assembly reconstruct the active `None` case rather than
the inactive CLR default state of the union carrier. Payload-bearing `.Some`
defaults and defaults for other union types are not compile-time parameter
constants.

Raven also recognizes optional parameters from imported .NET methods. Metadata
defaults, including those represented by
`System.Runtime.InteropServices.DefaultParameterValueAttribute` and
`System.Runtime.InteropServices.OptionalAttribute`, participate in calls in the
same way as source-declared defaults. When an imported optional parameter has no
stored literal default, Raven uses the parameter type's CLR default value. A null
metadata constant for a value-type parameter also represents `default(T)`; omission
zero-initializes the value instead of passing a null reference or running a constructor.
This includes `CancellationToken = default`. Reference-type null defaults remain null.

#### Caller information

An optional parameter can request information about its call site with an
attribute from `System.Runtime.CompilerServices`. This applies to both source
declarations and imported methods. An explicit argument always supplies the value.

| Attribute | Value supplied when the argument is omitted |
| --- | --- |
| `CallerMemberName` | Name of the enclosing member, including a field or property whose initializer contains the call |
| `CallerFilePath` | Path of the source file containing the call |
| `CallerLineNumber` | One-based source line of the call |
| `CallerArgumentExpression("value")` | Source text of the supplied argument for the parameter named `value` |

The parameter must have a default value and accept a standard implicit conversion
from the supplied type (`int` for a line number and `string` otherwise). If the
referenced argument is omitted, the expression parameter keeps its declared
default. When multiple caller attributes decorate the same parameter, precedence
is line number, file path, member name, then argument expression.

## Generic functions

Functions and methods can declare type parameters after their name:

```raven
func identity<T>(value: T) -> T {
    value
}

let number = identity(42)
let text = identity("hello")
```

Type arguments can usually be inferred from the arguments and expected result.
They can also be supplied explicitly:

```raven
let text = identity<string>("hello")
```

Local functions may be generic as well.

### Generic constraints

Constraints restrict which types can be used for a type parameter. They can be
written inline:

```raven
func process<T: class>(value: T) {
    // ...
}
```

or with a `where` clause:

```raven
func process<T>(value: T) where T: class {
    // ...
}
```

For a given type parameter, use either inline constraints or `where` clauses,
not both.

Supported constraints include:

* `class` — a reference type
* `struct` — a non-nullable value type
* `notnull` — a non-null type
* `unmanaged` — an unmanaged value type
* a base class type
* interface types
* `new()` — a public parameterless constructor

Multiple constraints are conjunctive: the type argument must satisfy all of
them.

When a constraint refers to another type parameter, substitution applies
through the entire constraint type. For example, in
`class Box<T, U: Bound<T[]>> {}`, choosing `int` for `T` requires `U` to
satisfy `Bound<int[]>`. This rule also applies during extension lookup.

At most one `class` or `struct` constraint and one base-class constraint may be
specified. Any number of interface constraints may be used, and `new()` may
appear at most once. Duplicate constraints are not permitted.

When several constraints are written, their order is:

1. `class` or `struct`
2. base class
3. interfaces
4. `new()`

Where supported by the enclosing declaration, generic type parameters may also
use `out` for covariance or `in` for contravariance.

### Constructing a type parameter

A `new()` constraint guarantees that the type argument can be constructed
without arguments. A `struct` constraint also provides that guarantee.
A `class` constraint alone does not.

```raven
func make<T>() -> T where T: new() => T()
```

On .NET, `T()` runs an explicit parameterless struct constructor when one
exists. Use `default(T)` for the zero-initialized value instead.
Passing arguments to `T` or calling it without a constructor guarantee
reports RAV1501. The compiler currently rejects object initializers on
`T()` (RAVT010). The experimental neoCLR target checks the constraint
but cannot yet emit this call (RAVT009).

## Local functions

Functions can be declared inside other functions, methods, and block bodies:

```raven
func calculate(value: int) -> int {
    func double(value: int) -> int => value * 2

    double(value) + 1
}
```

A local function declaration does not execute as a statement in its enclosing
body. It may appear after a `return` or a non-completing loop without being
unreachable code. Its body is analyzed independently, including ordinary
unreachable-code diagnostics within that body.

A local function is visible within its containing body and can capture values
from the enclosing scope:

```raven
func createCounter(start: int) {
    var current = start

    func next() -> int {
        current = current + 1
        current
    }

    // ...
}
```

Local functions support the same generic syntax and constraints as other
functions.

Bodies may also contain local `class`, `struct`, `record`, and `enum`
declarations when a helper type should remain local to that body.

## Function expressions

Functions do not need to have a declaration name. A function expression creates
a function value that can be stored, passed, or returned:

```raven
let add = (a: int, b: int) => a + b
```

The explicit `func` form is also available:

```raven
let addA = func (x: int) => x + 42

let addB = func (x: int) {
    x + 42
}
```

The shorter lambda form is convenient when the surrounding context already
makes it clear that a function value is expected:

```raven
let add = x => x + 42
```

Function expressions may use `async`, `static`, or both:

```raven
let load = async func (url: string) =>
    await client.GetStringAsync(url)
```

A function expression can optionally declare a local name for recursion:

```raven
let fib = func Fib(n: int) =>
    if n <= 1 then n else Fib(n - 1) + Fib(n - 2)
```

The name is visible only inside the function expression.

### Target typing

Function expressions are target-typed. When a compatible delegate type is known
from the surrounding context, Raven can infer parameter types from the
delegate's `Invoke` signature:

```raven
let write: (string) -> () = value => Console.WriteLine(value)
```

The same function expression can therefore be assigned to, passed to, or
returned as any compatible delegate type.

When invocation overloads include both completion-only and value-returning
callbacks, an initial completion-only delegate hint does not constrain the return
of an unannotated synchronous function expression. Raven retains parameter hints
while inferring the body result. Explicit value returns can therefore select a
value-returning callback such as `Func<int>` alongside `Action`. A uniquely known
`Action` target or an explicit return annotation remains authoritative.

When a completion-only target accepts a value-producing expression body,
the callback evaluates the expression once, discards its value and completes
with `unit`. For example, `let remove: () -> unit = () => items.Remove(7)`
discards the Boolean result of `List<int>.Remove` on .NET. An explicit
`return value` still requires a value-returning target.

When two applicable callbacks have matching parameter types and both return
`unit` after inference, their result conventions can still differ. On .NET,
a completion-only lambda selects `Action` over `Func<unit>` in this case.
For example, `Task.Run(() => { state.Value = 42 })` selects the overload that
returns `Task`. A CLI contract that represents completion with a stored unit
value prefers the callback with the generic result slot.

When a generic call still needs to infer a bare result type parameter such as
`TResult`, that parameter does not constrain an unannotated synchronous lambda's
body yet. Raven infers the result from the body, including `match` expressions
and explicit returns in blocks. A type parameter belonging to the enclosing
lexical scope remains a real target type; an incompatible arm still reports a
conversion error.

Invocation parameter hints respect a lambda's explicit parameter count. This
also applies to conditional-access calls: `values?.Select(value => value)` and
`values?.Select((value, index) => value)` use compatible one- and two-parameter
callback candidates, without inheriting errors from the other overload's hint.
Final overload selection still checks the complete signature and conversions.

Compatibility is based on the delegate's parameter types, `ref`/`out`
modifiers, and return type. Delegate types themselves are not implicitly
convertible to one another merely because their signatures match; converting
between distinct delegate types requires an explicit cast.

### Destructuring parameters

Function-expression parameters can destructure their input.

Positional deconstruction can unpack tuples and other positional values:

```raven
let pickSecond: ((int, string)) -> string =
    ((a, b)) => b
```

Parameter patterns must match every value of their resolved input type. Sequence
deconstruction can unpack a fixed-length array, or capture an entire sequence:

```raven
let sumPair: (int[2]) -> int = ([x, y]) => x + y
let count: (int[]) -> int = ([..items]) => items.Length
```

Patterns can be nested; each nested pattern must also cover its input:

```raven
let project: (((int, string), int[])) -> string =
    (((id, name), [..items])) =>
        "$id:$name:${items.Length}"
```

`[head, ..tail]` is refutable for `int[]`, because the input can be empty.
Likewise, `[x, y]` is refutable for an array without a guaranteed length, but
irrefutable for `int[2]`. Refutable parameter patterns report `RAV1618` at the
pattern that can fail. Bind the complete argument and explicitly handle the
remaining cases inside the body when conditional extraction is needed.
Ordinary exceptions from a getter or `Deconstruct` method do not make an
otherwise total pattern refutable.

Both `..name` and `...name` are accepted as rest syntax in sequence
deconstruction.

When binding keywords are omitted in a destructuring function parameter,
elements are bound as immutable values by default.

## Functions as values

Named functions and methods are first-class values. Referencing a function or
method without invoking it produces a callable value:

```raven
let writeLine: (string) -> () = Console.WriteLine

writeLine("Hello from Raven!")
```

This makes functions easy to pass to other functions:

```raven
func run(action: (string) -> ()) {
    action("ready")
}

run(Console.WriteLine)
```

The expected function type provides context for selecting a compatible method
overload.

If a method has a unique signature, Raven can often infer the function type:

```raven
let increment = Counter.Increment
```

An explicit cast to a function type also selects an overload. For example,
`(int -> int)F` selects a compatible overload of `F` that accepts and returns
an integer. Parentheses around the method reference preserve that context.
A cast to a non-callable type or a direct `as` test on a method group
reports `RAV2201`. To test a function value at runtime, bind it to a
variable first.

For overloaded methods, an explicit function type or another target-typed
context is needed to select the intended overload:

```raven
let writeLine: (string) -> () = Console.WriteLine
```

When a generic call has already established the delegate input types, method
group inference prefers an overload matching those inputs by identity over one
requiring a conversion. For example, with a `string[]` source,
`paths.Select(Path.GetFileName)` infers the result from the string overload.
The final delegate conversion still checks the complete signature.

Function types also work as explicit generic arguments in expressions, including
constructor calls such as `List<() -> ()>()`. Binding these expressions preserves
the normal constructor operation and initialization; unknown types inside the
function signature produce ordinary type diagnostics.

### Method-reference diagnostics

A method group cannot be used where no function or delegate type is available.
For example, `let callback = Logger.Log` reports `RAV2201` when the declaration
does not otherwise determine a callable signature. If more than one overload
matches the target, Raven reports `RAV2202`; if no overload has the required
signature, it reports `RAV2203`.

Instance method references capture their receiver:

```raven
class Counter {
    value: int = 3

    func Increment(delta: int) -> int {
        self.value + delta
    }

    func Run() -> int {
        let increment = self.Increment
        increment(7)
    }
}
```

Here, `increment` continues to invoke `Increment` on the same `Counter`
instance.

## Delegate conversions

Values of the same generic delegate type follow its declared variance: return
values may widen covariantly and parameters may narrow contravariantly through
implicit reference conversions. Nullable reference widening is supported;
boxing and unsafe nullable narrowing do not make a variant conversion valid.

## Captured values

Local functions and function expressions can capture locals, parameters, and
`self` from their enclosing scope. Captured mutable variables remain shared, so
changes are visible to every function that captures the same variable. Passing
that variable by `ref` or `out` updates the same storage. This includes a local
declared by `out var` and captured by a later lambda.
A lambda that calls a local function or converts it to a delegate also
retains access to the outer variables that function needs, even when the
function is declared later or reaches those variables through another call.
In an instance member, local functions capture the enclosing instance for both
explicit `self` access and unqualified instance fields, properties and method
calls. Declaring a local function after its call does not change that capture.
For a struct, capturing `self` copies the receiver into the closure. Later
changes to the caller's struct do not change that copy.
References inside object-constructor arguments, initializer entries and union-case
payload expressions participate in capture analysis just like ordinary invocation
arguments, including nested calls and conversions.

```raven
var count = 0

let next = () => {
    count = count + 1
    count
}
```

`static func` declarations and static function expressions do not capture
enclosing state. An ordinary function nested inside a static function can
capture the static function’s own parameters and locals. It cannot capture
state from outside that static function. `self` is likewise unavailable in
static contexts.

`base` is available in instance members of classes that have a base class.
Calling a member through `base` dispatches directly to the selected base member
rather than through an override on the current class.

Raven implements captures using compiler-generated closure storage. Nested
capturing functions share the relevant closure state so that all references to
a captured variable observe the same value. Non-capturing function expressions
use the same general callable representation without capture fields.

## Attributes

Functions and their parameters may carry .NET attributes:

```raven
[Trace]
func compute(x: int) -> int => x * 2
```

Attributes can also target the return value:

```raven
[return: MaybeNull]
func find(name: string) -> string {
    // ...
}
```

Parameter attributes use the same attribute syntax supported by other
function-like declarations.

Explicit attribute targets are validated according to where they appear:

* `[assembly: ...]` and `[module: ...]` apply at compilation-unit scope.
* `[type: ...]` applies to type declarations.
* `[method: ...]` applies to functions and methods, and can target a synthesized
  primary constructor where applicable.
* `[return: ...]` applies to callable return metadata.
* `[param: ...]` and `[parameter: ...]` apply to parameters.
* `[property: ...]` applies to properties.
* `[field: ...]` applies to fields or synthesized backing fields where
  applicable.
* `[event: ...]` applies to events.
* `[class: ...]`, when followed by a blank line at namespace scope, applies to
  the synthesized `NamespaceMembers` class of the enclosing lexical namespace.
  Without that separation it is treated as a target on the following member
  and rejected there.

## .NET delegate interoperability

Raven function values interoperate with .NET delegates. When a function
expression is used where a delegate type is expected, its parameters and return
value are checked against the delegate's `Invoke` signature.

Method references use the same target-typing rules. For example:

```raven
func Run(action: System.Action<string>) {
    action("ready")
}

Run(Console.WriteLine)
```

selects the `Console.WriteLine(string)` overload.

When a referenced method requires implicit conversions to match the target
delegate signature, Raven may synthesize an internal bridge that performs those
conversions before invoking the method. By-reference parameters are storage
contracts: their `ref`/`out`/`in` kinds and underlying storage types must match.
Value-parameter variance does not permit a reference to one storage type to be
passed as another. Reference nullability annotations do not change storage
identity, while nullable value types remain distinct storage types.

If a function signature cannot be represented by an existing framework
delegate—for example because it contains `ref` or `out` parameters—Raven can
synthesize a compatible delegate type:

```raven
class Accumulator {
    static func TryAccumulate(ref state: int, out doubled: int) -> bool {
        state = state + 1
        doubled = state * 2
        true
    }

    static func Execute(value: int) -> int {
        let callback = Accumulator.TryAccumulate

        var current = value
        var doubled = 0

        callback(&current, &doubled)

        current + doubled
    }
}
```

Imported methods may also use
`System.Runtime.CompilerServices.OverloadResolutionPriorityAttribute`. When
multiple applicable candidates belong to the same overload set, Raven keeps the
highest-priority candidates before applying normal overload comparison.
Selection must not depend on declaration order. After priority filtering, a
candidate defeated by another applicable candidate is removed. If multiple
distinct candidates remain, the call is ambiguous. A later candidate that improves
one of two tied candidates does not resolve the tie unless it also defeats the
other candidate. Crossing parameter preferences remain ambiguous.


Delegate bridges use the emitted return signature when adapting Unit and explicit
`System.Void` returns. A source function returning Unit can emit a CLI no-result
method; invoking it must not discard a stack value that was never produced.

## Native function category constraints (neoCLR target)

**neoCLR only.**

On the neoCLR target, `where T: func` restricts a type argument to a structural
function signature. For example, the validated `FunctionSlot<T> where T: func`
fixture stores `T` and returns it; a consumer constructs
`FunctionSlot<(int) -> int>`, retrieves that concrete function and invokes it.
`System.Func<int, int>`, `System.Action`, arbitrary objects with `Invoke`, and
unconstrained type parameters do not satisfy this category. A parameter already
constrained with `func` can be forwarded. `func` must be the sole constraint.

The constraint does not describe the parameters/result of `T`, so a generic body
cannot call `T` solely because it has this constraint. Function-signature bounds
such as `where T: () -> T2` are a separate design and are not enabled for native
emission by this feature. With a configured runtime introspection capability,
function types and `func`-constrained parameters expose a read-only `Function`
property. A function-typed slot holds a function value; this structural member
requires no nominal base. Member enumeration, binding and IDE completion report
it, but do not invent an `Invoke` signature for an unknown `T`.

```raven
func Inspect<T: func>(handler: T) {
    let function = handler.Function
}
```

The optional member type comes from the explicit runtime contract. neoCLR supplies
`System.Introspection.MethodInfo`; runtime support is required, and absence of the
capability leaves the member unavailable. Named method arguments can infer their
natural structural function type when passed to a `func`-constrained parameter.
This does not introduce a general observer API or implicit dynamic invocation.

The parser exposes `FunctionConstraintSyntax.FuncKeyword`; semantic symbols retain
`TypeParameterConstraintKind.FunctionType`. Ordinary Raven/.NET rejects this
constraint with RAV0365 instead of substituting a nominal Delegate bound. Native
emission supports generic class parameters and generic function/method parameters.
For example, `func Keep<F>(callback: F) -> F where F: func => callback`
preserves the category through separate native providers. A caller may forward a
method parameter carrying the same requirement; arbitrary class-parameter forwarding
into a constrained generic method is not yet qualified. This is a native target
feature of the shared compiler; it is not part of the .NET language profile.
Existing .NET function mappings are unchanged.

Static local functions can call other explicitly static local functions in the
enclosing lexical scope, including siblings declared later in the same block.
This does not permit capturing enclosing locals/parameters or calling nonstatic
local functions across that static boundary.

## Expression-tree conversions (.NET only)

A lambda can target `System.Linq.Expressions.Expression<TDelegate>` when
`TDelegate` is a delegate type and the lambda body supports expression-tree
lowering. Recognition uses the generic definition's namespace and metadata name,
not merely the source name `Expression`. A user type named `Expression<T>` in
another namespace does not receive this conversion. Aliases to the framework
expression type and its delegate argument preserve their meaning.

A lambda with an inferred delegate type retains that callable value when
converted to `object`. To pass a tree through an `object` parameter, first
assign the lambda to an `Expression<TDelegate>` variable.

See [feature meaning](../feature-meaning.md#expression-trees-represent-typed-operations-as-data)
for the distinction between callable values and inspectable operation graphs.

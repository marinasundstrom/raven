# Calls

Calls run functions and methods with a set of arguments. Raven uses the same
call syntax for function values, constructors, and types that define an
invocation operator.

```raven
Foo(1, 2)
Console.WriteLine("Test")
```

The expression before `()` is the call target. It may be a named function, a
method, a function-valued expression, a type being constructed, or a value whose
type defines an invocation operator.

## Explicit method type arguments

A [partial type argument list](extensions.md#partial-explicit-type-arguments)
fixes the trailing method type parameters. The remaining parameters are
inferred from the call. A constraint failure rules out that overload.
If another overload applies, the rejected overload's constraints produce
no diagnostic.

## Receiver names shared with their types

For an invocation such as `Color.Pick(...)`, a simple receiver name may refer to
both a value and its own type. When a property, field, parameter or local named
`Color` has type `Color`, static and instance method candidates participate in
overload resolution. A selected static call uses the type meaning without reading
the value or evaluating its getter. A selected instance call evaluates the value
receiver once and retains ordinary accessibility, static-context and nullable
receiver checks. Unrelated value types do not receive this interpretation.

```raven
class Color {
    static func Pick(value: int) -> int => 1
    func Pick(value: string) -> int => 2
}

class Probe {
    static func Choose(Color: Color) -> int => Color.Pick(1)
    static func Read(Color: Color) -> int => Color.Pick("x")
}
```

This follows the [C# identical-simple-name/type-name rule](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/expressions#12872-identical-simple-names-and-type-names)
for member invocations. Nullable reference annotations do not introduce a new
underlying type; nullable value wrappers remain distinct. Method-group
conversion to a function value is a separate binding path.

For an unqualified call such as `Color(42)` inside a static method, an instance
field or property named `Color` of type `Color` or annotated reference type
`Color?` cannot supply a receiver. If the type is in scope, ordinary constructor
lookup applies. A local or parameter named `Color` still takes precedence.

```raven
class Color(val Code: int) {}

class Palette {
    val Color: Color? { get; } = null

    static func Create() -> Color => Color(42)

    static func Apply(Color: (int) -> int) -> int => Color(42)
}
```

## Constructor type inference

When a call omits a generic type's arguments, Raven first tries to infer
them from the constructor arguments. Named arguments use the same
case-insensitive label matching as overload resolution. Array inference
requires matching ranks and distinguishes vectors from rectangular arrays.

If the arguments alone do not close the type, the expected type can
supply the missing context. For example, inside a generic method with
type parameter `T`, the declaration `let box: Box<T> = Box()` uses the
method's `T`, even when `Box` also declares a parameter named `T`.
An expected union type can likewise supply type arguments for its cases.

## Generic overload specificity

When generic overloads have equivalent constructed parameter types, ignoring
nullable reference annotations, Raven compares their declared parameter shapes.
A concrete type shape is more specific than a type parameter; the comparison
also applies inside matching generic types, arrays, and structural function
signatures (matching parameter count and reference kinds). For example,
`Func<Task<T>>` is more specific than `Func<T>` when both accept a
`Func<Task<int>>` argument. For neoCLR structural callbacks, `() -> Task<T>` likewise wins over `() -> T`
when both accept `() -> Task<int>`. Specificity is compared across both input
and result types; conflicting preferences remain ambiguous. Explicit type
arguments still constrain selection.

When callback shape filtering leaves one generic overload, Raven infers callback
input types from the ordinary arguments before binding the callback body. For
example, `numbers.Zip(words, (number, word) => word.Length + number)` infers the
second parameter from `words`, even though `Zip` also offers overloads without a
result selector.

## Lambda result conversions

For synchronous lambda arguments, applicable callable targets with the same input
parameter signature are compared by their result conversions. For example, an
integer-valued selector prefers `Func<T, int>` over `Func<T, long>` or
`Func<T, decimal>`. A provisional delegate chosen while binding another candidate
does not determine the winner. Unrelated result targets such as `double` and
`decimal` remain ambiguous when neither is better. When both a value-returning
and a unit-returning callback are applicable, the value-returning target is
preferred. Unrelated nominal delegate types with identical signatures remain
ambiguous. The same rule applies to
neoCLR structural callable signatures.

Generic callback input types can be inferred separately for each overload from
ordinary arguments. A static call to an extension method supplies its first
parameter explicitly: `Enumerable.Sum(items, item => item.Width)` and
`items.Sum(item => item.Width)` retain the same selector semantics.

## Optional arguments

When the target has optional parameters, omitted trailing arguments are filled
using the defaults declared on the parameter list. Supplied arguments are
matched positionally before defaults are considered.

## Collector parameters

A collector parameter must be the final parameter. Use `params items: int[]`
to specify the collection type. The type must be a one-dimensional array
or provide the generic enumerable contract. An unrelated interface named
`IEnumerable<T>` does not qualify and reports RAV0924.

With a trailing `...`, an existing collection type is preserved. Otherwise
the declared type is the element type. For example, `items: int ...` binds
as `IList<int>` when that interface is available, with an array fallback
when it is missing. A nullable reference annotation preserves the collection
type. A nullable value type is collected as an element.

Passing a compatible array to an array collector uses the normal form of the
call. For example, when both `Pick<T>(item: T)` and `Pick<T>(params items: T[])`
accept an `int[]` by identity conversion, the more specific array signature wins.
A nullable reference annotation on the array preserves this identity conversion.
At call sites, extra positional arguments are packed into the collector.
`...expr` expands an existing sequence into it. Delegate declarations preserve
collector parameters too.

**.NET metadata:** explicit array collectors such as `params items: int[]` export
parameter-array metadata, so C# callers can omit the array or supply individual
arguments. Non-array collectors, including the `IList<T>` convenience form, export
`System.Runtime.CompilerServices.ParamCollectionAttribute` when supplied by the
selected framework references. C# versions supporting collection parameters can
then use expanded arguments. On older frameworks without that attribute,
foreign callers must pass the collection explicitly. Raven calls still support
expanded arguments independently of this metadata.

A nullable collection annotation does not disable collection of arguments,
including when selecting among overloads of source or imported methods. For
example, `params items: int[]?` and `params items: IEnumerable<int>?` accept
expanded arguments and an omitted argument (packed as an empty collection).
Passing `null` explicitly uses the normal collection form and preserves null.
Nullable array collectors also export parameter-array metadata.

When a variadic parameter collects delegates, each expanded lambda
receives the element delegate as its target type. For example, given
`func Measure(params callbacks: Func<string, int>[]) -> int`, both
`Measure(x => x.Length)` and `Measure(x => x.Length, y => y.Length)`
infer `string` for every lambda parameter. An argument supplying the
entire array retains the array target type.

A leading-dot member can also use the element type of a collector.
For example, given `func Paint(colors: Color ...) -> unit`, the calls
`Paint(.Red)`, `Paint(colors: .Red)`, and `Paint(.Red, .Blue)` resolve the
members on `Color`. In `Paint([.Red, .Blue])` the collection literal takes
the collection target and each element gets the corresponding element
type. The same rules apply to constructor calls.

## Named arguments

Arguments may be named with `name: expression`. Named arguments may appear in
any order, but positional arguments after a named argument must correspond to
parameters after the right-most named argument and must not duplicate an
already supplied parameter. Unknown and duplicate names reject the candidate.
A named collector argument supports both normal and expanded form. An argument
that converts to the declared collection type uses normal form; otherwise, an
argument that converts to the element type is packed as one element. For `params values: int[]`, both `Count(values: [1, 2])` and
`Count(values: 1)` are valid. Repeating a collector's name is still a duplicate,
including when both named arguments use `...` expansion.
This syntax applies to functions, object creation, constructor initializers,
and attributes; `name = expression` is not call-argument syntax.

```raven
func makePoint(x: int, y: int, label: string = "origin") -> string {
    return "$label: ($x, $y)"
}

func sum(items: int ...) -> int {
    return items.Length
}

let swapped = makePoint(y: 2, x: 1)
let mixed = makePoint(3, label: "axis", y: 0)
let invalid = makePoint(x: 1, 2) // error
let total = sum(1, 2, 3)
let values = [4, 5]
let expanded = sum(...values)
```

## Function-valued arguments

Function values are passed using ordinary function-expression syntax:

```raven
func use(action: () -> int) -> int {
    return action()
}

let result = use(() => 42)
```

## Callable objects

If the target value's type defines an invocation operator through a `self`
method, `value(...)` invokes that member. Invocation operators can be declared
on classes or interfaces. A class may make one `virtual` or `abstract` so a
derived class can override the call behavior.

See [Parameters, overloading, and
operators](parameters-overloading-and-operators.md#invocation-operator) for
declaration syntax and overload rules.

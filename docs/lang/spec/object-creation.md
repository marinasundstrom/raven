# Object creation and copying

Create an object by calling its type with the values required by its
constructor. Raven deliberately uses ordinary call syntax instead of `new`:

```raven
let builder = StringBuilder()
let person = Person("Ada", 36)
let values = List<int>()
```

A standalone type name is not a value or a constructor call. Write `Person()`
when invoking a parameterless constructor.

Constructor arguments follow the same positional, named, optional, and
collector rules as other calls.

## Default value-type construction

A value type can be constructed without arguments even when its metadata has no
explicit parameterless constructor. For example, `System.HashCode()` and
`System.Guid()` produce the zero-initialized value. A declared parameterless
constructor executes its body instead. Object initializers run after construction.
`default(T)` always produces the default value, independently of a declared
constructor. Classes continue to require an applicable accessible constructor.

## Generic constructor inference

When a generic type is called without explicit type arguments, Raven can infer
them from the constructor arguments. Function expressions also receive target
types from the candidate constructor:

```raven
open class Endpoint {
    init(handler: Delegate) {}
}

class GET<T> : Endpoint {
    init(pattern: string, handler: T -> string) : base(handler) {}
}

let route = GET("/{id:int}", func (id: int) => id.ToString())
// route: GET<int>
```

Omitting the type-argument list intentionally leaves the terminal type name
open while constructor candidates are considered. This is a Raven-specific
source rule; the selected result is still an ordinary constructed CLR generic
type. By contrast, an authored type-argument list always requests its exact
arity, including on qualified and nested type names. `Container.Item<int>`
therefore cannot resolve to a non-generic `Item` or to `Item<T1, T2>`.

If generic and non-generic types have the same name, an applicable non-generic
constructor is preferred. Otherwise Raven selects the one generic type whose
arguments can be inferred. If several generic candidates succeed, the call is
ambiguous; write explicit type arguments or use a different qualified type
name.

## Object initializers

An object initializer sets named members or adds content as part of creating an
object:

```raven
let window = Window {
    Title = "Main"
    Width = 800
    Height = 600
}
```

A bare type followed by braces invokes its parameterless constructor. Braces
can also follow an explicit constructor call. Put the opening brace on the
same line as the closing parenthesis. In statement position a brace on the
next line starts a separate block.

```raven
let person = Person("Ada") {
    Age = 36
}
```

Raven constructs the object, then evaluates initializer entries from left to
right in source order.

### Member entries

A member entry assigns a writable property or field. `init` accessors are
available because the object is still in its initialization phase:

```raven
class Settings {
    val Theme: string { init; }
    val FontSize: int { init; }
}

let settings = Settings {
    Theme = "Dark"
    FontSize = 14
}
```

Each entry targets an accessible instance member. A direct assignment
requires a writable field or an accessible `set` or `init` accessor. The
value expression follows ordinary assignment rules. For example, it cannot
use the new object's initialization phase to write another object's
init-only property.

A compound assignment such as `+=` reads the current value before storing
the result, so a property must also have an accessible getter. For events,
`+=` subscribes and `-=` unsubscribes.

```raven
let button = Button {
    Clicked += () => Console.WriteLine("clicked")
}
```

The braces are initializer syntax, not constructor arguments. Pass a function
inside the ordinary argument list when the constructor expects one.

### Content entries

A standalone expression inside an initializer is a content entry. If the type
has a mutable instance `Content` property, the first content entry initializes
it under the same accessibility rules as an explicit `Content = value` entry.
Otherwise Raven looks for a compatible instance `Add(T)` method and adds each
entry in order.

## Required members

A `required` field or property must be definitely assigned before construction
finishes:

```raven
class Person {
    required val Name: string { init; }
    required val Age: int { init; }
}

let complete = Person { Name = "Ada", Age = 36 }
let incomplete = Person { Name = "Ada" } // error: Age is required
```

A required field must be mutable. A required property must have an accessible
`init` or `set` accessor. `required` is not permitted on `const`, `static`, or
read-only members.

Required members declared by a base type remain required when constructing a
derived type.

### Constructors that satisfy requirements

A constructor marked with
`System.Diagnostics.CodeAnalysis.SetsRequiredMembersAttribute` promises to
initialize every required member. Calling it does not require an object
initializer.

A synthesized record primary constructor makes the same promise:

```raven
record Person(Name: string, Age: int)

let person = Person("Ada", 36)
```

When Raven checks a construction, it collects required members from the type and
its base types. A constructor that sets required members completes the check.
Otherwise, the object initializer must assign every required member,
including members of constructed generic types. Each initializer satisfies
only its own object's requirements. Assigning `Name` on a nested child does
not initialize the parent's `Name`. Missing assignments report `RAV0905`.

On .NET, these checks also apply to required fields and properties
imported from other assemblies.

Primary-constructor promotion and record value shape are described under [Type
declarations and initialization](type-declarations-and-initialization.md).

## With expressions

A `with` expression creates a changed copy without mutating the original:

```raven
record Point(X: int, Y: int)

let origin = Point(0, 0)
let moved = origin with {
    X = 10
}
```

The receiver is evaluated once. Assignment values are evaluated from left to
right. Listing the same member more than once produces `RAV0241`.

Each entry names an instance field or property. When Raven writes to a
copy, the field must be writable or the property must have an accessible
`set` or `init` accessor. This applies to record clones as well as struct
copies. Required members can be updated. The expression supplying the new
value cannot use this permission to write an init-only property on another
object.

A convention method can accept a replacement for a getter-only property.
For example, `item with { Number = 2 }` can call `item.WithNumber(2)` even
if `Number` has no setter.

For structs, including record structs imported from Raven or C#, Raven makes an
ordinary value copy and applies the assignments to that copy. The receiver is
evaluated once; the original value is unchanged. An empty `with { }` also returns
a value copy. This does not call a copy constructor, `Clone`, or a custom `WithX`
method. Updates require writable instance members: `init` setters are permitted,
but readonly fields, getter-only properties, inaccessible setters and static
members are not valid targets. Reference-valued fields are copied shallowly.

For record classes, Raven clones the record and applies the assignments. Synthesized
record copying follows the record's positional value shape, including inherited
and non-public positional properties. A record-class copy preserves the receiver's runtime
type even when the expression uses a base-record type; updates apply to a new
instance and leave the original unchanged. Copying is shallow: reference-valued
members retain their referenced objects unless replaced by an update.

**.NET interop:** C# consumers can use `with` on emitted Raven record classes,
including base-typed references and generic records.

A synthesized record-class copy constructor is protected on an inheritable
record and private on a sealed record. Its parameter is named `original`,
so a derived C# record can call `base(original: value)`. A declared copy
constructor retains the name chosen by its author. A derived copy constructor
calls its parent copy constructor even when the parent comes from another
assembly.

### Copy conventions for other types

For non-record reference types, Raven tries the following conventions in
order, even for a single assignment. It uses the first applicable strategy.

1. Call an instance `Update(...)` method whose parameter names correspond to
   readable members. Written assignments provide replacement arguments; other
   parameters receive the current member values.
2. Call an instance `With(...)` method using the same parameter-name convention.
3. For each `X = value` entry, call a one-parameter `WithX(value)` method in
   source order.
4. Use a parameterless `Clone()` method, falling back to an accessible copy
   constructor. This path writes the assigned members on the copy, so properties
   need accessible setters or `init` accessors and fields must be writable.

The same rules apply to imported methods. For `Update` and `With`, Raven
looks for a readable instance member by capitalizing the first letter
of each parameter name, then tries the original spelling. For example,
both `number` and `Number` can identify the property `Number`. Each member
can supply only one parameter, and every explicit update must be used.
A property needs an accessible getter to participate in this mapping.

These two conventions take parameters by value. Raven skips generic
`Update`, `With` and `Clone` methods that would require type arguments.
An inapplicable convention does not prevent Raven from trying the next
strategy. Missing `WithX` methods do not cause diagnostics when a copy
strategy applies.

Record cloning precedes all of these conventions. If no strategy applies,
Raven reports `RAV0240` because the type does not support `with`.

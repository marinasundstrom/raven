# Classes, structs, and interfaces

Classes and structs group data with the operations that work on it. Use a class
when identity, shared mutable state, inheritance, or a resource lifecycle is
part of the model. Use a struct for a compact value with copy semantics.

```raven
class Counter(private var count: int = 0) {
    val Count: int => count

    func Increment() {
        count = count + 1
    }
}

struct Point(val X: double, val Y: double)
```

An interface describes behavior that several otherwise unrelated types can
provide:

```raven
interface IPrintable {
    func Print()
}

class Report : IPrintable {
    func Print() {
        Console.WriteLine("Report")
    }
}
```

Classes, structs, and interfaces can contain methods, properties, indexers,
events, nested types, and other members appropriate to their kind. They support
generic parameters and constraints, access control, and partial declarations.

Type declarations at namespace scope default to `internal`; use `public` to
export them from an assembly. Members declared inside a type default to
`public`, although their effective visibility can never exceed that of the
containing type.

## Learn about types and members

* [Type declarations and initialization](type-declarations-and-initialization.md)
  covers primary constructors, fields, generic types, initializers, records,
  static classes, and ref structs.
* [Properties and events](properties-and-events.md) covers stored and computed
  properties, accessors, indexers, backing fields, and events.
* [Inheritance and partial types](inheritance-and-partial-types.md) covers base
  types, open and sealed hierarchies, overrides, and declarations spread across
  several source files.
* [Parameters, overloading, and operators](parameters-overloading-and-operators.md)
  covers parameter behavior, method selection, custom operators, and callable
  objects.
* [Interfaces](interfaces.md) covers interface inheritance and implementation.

### Constructor accessibility

If a non-static class declares no instance constructor, the compiler
provides a parameterless one. It is protected on an abstract class and
public on a concrete class. A static constructor does not suppress it.
An explicit constructor keeps its declared accessibility.

For an ordinary constructor call, overload resolution ranks constructors
accessible at the call site. A private exact match cannot hide an accessible
overload that accepts the argument through an implicit conversion. If only
a private constructor matches, the call reports an accessibility error.

### Struct constructor delegation

A struct or record struct with parameterized constructors retains its implicit
parameterless value constructor unless an explicit parameterless constructor is
declared. Calling that implicit constructor zero-initializes the value. An explicit
constructor delegating with `: self()` performs this initialization before its own
field initializers and body. This follows C# value-type construction semantics.

### Type names shared with values in static data access

A simple name that denotes both a type and a value of that same type can select
static fields and properties through the type meaning. For example, a property
`PerformanceInstrumentation: PerformanceInstrumentation` does not prevent
`PerformanceInstrumentation.Disabled` from selecting the type's static property.
The instance property getter is not evaluated. This also covers enum constants.
Different value types and qualified value receivers such as
`self.PerformanceInstrumentation` retain ordinary value lookup. This rule does not
change method overload selection or constructor-invocation syntax.

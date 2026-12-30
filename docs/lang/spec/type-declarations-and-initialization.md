# Type declarations and initialization

Classes and structs group related data and behavior into a type. Their
initialization rules ensure that a new value has the members it needs before it
is used.

Raven supports classes and structs with properties, methods, constructors,
indexers, fields, and const members. The model is property-first: `val`/`var`
declarations in type bodies define properties by default. Explicit `field` and
`const` declarations provide explicit storage forms when needed.

Modifiers follow the .NET object model. For example, an `abstract` member
requires an abstract containing type, and `override` requires a matching
virtual base member.

```raven
class Counter(name: string) {
    val Name: string => name
    private field _value: int = 0

    var Value: int {
        get => _value
        private set => _value = value
    }

    // Indexer
    this[i: int]: int {
        get => _value + i
    }

    func Increment() -> () => _value = _value + 1
}
```

## Member rules

* `val`/`var` type members declare properties.
* `field` declarations are explicit storage members.
* `const` declarations are compile-time constants and map to CLR literal fields.
* Accessor-level access (e.g., `private set`) is supported.
* Methods/ctors/properties/indexers may use arrow bodies.
* Abstract properties declare accessor contracts without backing storage. This
  applies both to explicit accessor lists and shorthand `abstract val`/`abstract
  var` declarations; initialization requirements belong to stored implementations.
* Members can be marked `static` to associate them with the type rather than an instance.
* Members that intentionally hide inherited members should use the `new`
  modifier; otherwise the compiler reports `RAV0331`. Method and field hiding
  checks consider base members accessible from the declaring type; an inaccessible
  private base member does not require `new`.
* A member name cannot match its immediate containing type name.

Delegate types are documented in [Delegate declarations](delegate-declarations.md).

## Primary parameters and explicit members

A primary-constructor parameter is available in instance field and property
initializers. In ordinary member bodies, an explicitly declared member with the
same name takes precedence over that parameter. Such a member does not acquire a
second implicit capture field under the same name. This also applies to constants
and members introduced by macro expansion.

```raven
class Label(value: int) {
    private readonly field value: string = value.ToString()

    func Get() -> string => value
}
```

Here the initializer reads the integer parameter, while `Get` reads the string
field. Partial declarations share the same primary parameter scope, regardless
of which file is queried first. Semantic queries report the parameter in the
initializer and the explicit member in the member body.

A plain parameter used only to forward a base argument or compute an
instance field or property initializer needs no separate instance field.
For example, after construction this class needs only the length and
the prefix. It can release the original text.

```raven
class LabelInfo(text: string, prefix: string) {
    val Length: int { get; } = text.Length

    func Display() -> string => prefix
}
```

Here `prefix` needs private storage because `Display` reads it later.
A struct's default field-based equality can therefore depend on the
computed value without also depending on the original constructor input.
Use `val` or `var` to make the input an explicit property.

## Static classes

Classes marked `static` are utility containers. They are implicitly `abstract`
and `sealed`, and all members must be `static`. Instance fields, methods,
constructors (including primary constructors), properties, events, or indexers
are not permitted inside a static class.

Use `final` alongside `override` to seal an override and prevent further
overrides in derived types (`final override` in Raven, equivalent to C#'s
`sealed override`). Applying `final` without `override` reports `RAV0309`.

## Ref structs

Ref structs are available for specialized stack-only and interop abstractions.
Their declarations, managed-reference fields, lifetime rules, and generic
anti-constraints are documented under
[Ref structs and ref safety](ref-structs-and-ref-safety.md).

## Fields and constants

Fields are explicit CLR storage members. Use them when source code needs direct
control over storage/layout (for example interop with `StructLayout` and
`FieldOffset`, fixed buffers, or ABI-sensitive layouts).

```raven
class Counter {
    private field _count: int
    private readonly field _id: int = 42
}
```

`const` declarations are separate member declarations:

```raven
class MathConstants {
    const Pi: double = 3.141592653589793
}
```

These fields are implicitly static and remain compile-time constants.
On .NET, most constants use the CLI constant table. A `decimal` constant
uses a static readonly field with `DecimalConstantAttribute` and an
initializer for runtime reads. Optional `decimal` parameters use the same
attribute to preserve the exact default value.

Qualified constant fields from referenced assemblies can initialize other constants.
Their declared numeric type and value are preserved, including floating-point NaN
and infinity. Reading a property or an ordinary static field is not a constant
expression.

## External constants

An `extern const` declares a typed constant whose value may be supplied by the
build host:

```raven
extern const SampleRate: int = 1000
extern const DeviceName: string = "RavenDevice"
extern const DeviceId: string
```

The declaration must include an explicit type; omitting it reports `RAV0178`.
An initializer is a source default and may be overridden externally. A
declaration without an initializer is required, and reports `RAV0176` unless
the build supplies a value. Supplied text is converted using invariant
formatting and validated against the declared Raven type; a failed conversion
reports `RAV0177`. It is never parsed as Raven source code. When a build value
overrides a source initializer, informational diagnostic `RAV0179` names the
declaration but deliberately omits both values so build secrets are not copied
into logs.

Once its value is selected, an external constant behaves like an ordinary
typed constant throughout the program. Provider precedence is:

1. command-line value;
2. evaluated `.rvnproj` value;
3. source initializer.

See [Raven compiler](../../compiler/raven-compiler.md) and
[Project system](../../compiler/project-system.md) for provider syntax.

## Generic types

Classes and structs optionally declare type parameters immediately after the
type name. The parameters become part of the type's identity and are available
throughout the member list.

```raven
class Box<T> {
    val Value: T { get; }

    init(value: T) { Value = value }
}

let ints = Box<int>(1)
let words = Box<string>("ok")
```

Instantiating a generic type supplies type arguments between `<` and
`>` in the same order the parameters were declared. The compiler emits standard
CLR constructed types, so Raven generics interoperate seamlessly with existing
.NET APIs. When a type argument itself is generic, nest the constructions as
needed (`Dictionary<string, List<int>>`).

Each nested type supplies only its own type arguments. For example, given
`Outer<T>`, a nested class `Middle` and its nested class `Inner<U>`, the
type `Outer<int>.Middle.Inner<string>` binds `T` to `int` and `U` to
`string`. Members of `Inner` can use both parameters even though `Middle`
declares none.

Type parameters support constraints using the `:` syntax. After the colon,
specify `class`, `struct`, and/or nominal types that the argument must derive
from or implement. Constraints are comma-separated and may appear in any order.

```raven
class Repository<TContext: class, IDisposable> {
    init(context: TContext) { /* ... */ }
}
```

The compiler enforces the constraint set whenever the generic type is
constructed. An argument that violates a constraint reports `RAV0320` and
identifies the unmet requirement. Reference nullability annotations do not change
nominal type membership: a nullable reference to a derived class still satisfies
a bound on its base class. Explicit `notnull` constraints remain separate checks,
and nullable value types retain their distinct runtime type. This does not permit
assigning a nullable expression to a nonnullable storage location.

Explicit constructor type arguments can use parameters of the containing generic
type. For example, inside `Box<T>`, `Box<T>(value)` constructs another instance with
the same type argument; `T` does not need to be concrete at compile time. This also
applies to qualified calls such as `Examples.Box<T>(value)`.

Generic type arguments may be inferred from constructor arguments when the type
name is invoked without an explicit `<...>` list. This includes function
expressions passed to function-type or delegate-shaped constructor parameters:

```raven
open class Endpoint {
    init(handler: Delegate) {}
}

class Route<T> : Endpoint {
    init(pattern: string, handler: T -> string) : base(handler) {}
}

let route = Route("/{id:int}", func (id: int) => id.ToString())
// route : Route<int>
```

When same-named non-generic and generic types are both in scope, a matching
non-generic constructor is selected first. If the non-generic constructor is not
applicable, Raven may infer and select a same-named generic type. Multiple
successful generic candidates are ambiguous.

## Accessibility

Types and members accept the standard access modifiers. Applying more than
one keyword produces the expected CLR combinations:

| Modifier syntax            | Meaning |
|----------------------------|---------|
| `public`                   | Visible from any assembly. |
| `internal`                 | Visible only within the current assembly. |
| `protected`                | Visible to the declaring type and to derived types. |
| `fileprivate`             | Visible only from the current source file. |
| `protected internal`       | Visible to derived types or any code in the same assembly. |
| `private protected`        | Visible to derived types declared in the same assembly. |

Default accessibility depends on the declaration context:

* Namespace-level types—including classes, structs, records, interfaces,
  enums, unions, delegates, and extension declarations—default to `internal`.
  A namespace-level declaration must use `public` to become part of the
  assembly's exported API. Because `public` changes the assembly boundary in
  this position, it is not redundant.
* Nested types are type members and default to `public`.
* Other type members (fields, methods, properties, indexers, constructors, and
  lifecycle blocks) default to `public` for classes, structs, and interfaces.
  Narrower visibility requires an explicit modifier such as `private`,
  `internal`, or `protected`.

Constructors and lifecycle declarations follow these rules as well.

Accessibility composes through containment. A public member of an internal
type is effectively internal because callers outside the assembly cannot name
its containing type. This keeps the assembly export boundary explicit without
requiring access modifiers throughout implementation-only types.

This asymmetry is intentional. In an application or in implementation-only
library code, namespace-level declarations need no modifier because they stay
inside the assembly. In a class library, `public` visually identifies the
declarations deliberately exposed to referencing assemblies. Within a type,
members need a modifier only when access is narrowed. The result is less
modifier noise and a smaller cognitive burden when scanning either an
assembly's exported surface or a type's private implementation details.

An explicit `public` modifier remains legal on a type member even when public
is the default. The compiler may report the style diagnostic `RAV0908` for the
redundant modifier; projects that prefer explicit member accessibility may
suppress that diagnostic and enforce their convention with an analyzer.

`fileprivate` is a source-level restriction for type-like declarations. The compiler enforces same-file visibility during binding, and mangles the emitted metadata name for the generated type so file-local helpers do not publish a stable CLR-facing type name.

## Initialization model

A primary constructor takes its parameters from the type header. Its
optional body is a bare block at the start of the member list. It can
refer to the primary parameters. A type can have at most one such block.

Writing `init { ... }` declares a parameterless constructor, even when
the type already has a primary constructor. Use the bare block when
construction must require the header arguments.

`static init { ... }` provides type initialization, and `finally { ... }`
provides finalization logic.

Static field initializers share one type initializer with the static
constructor or `static init` block. This holds across all parts of a
partial class. A field initializer in another part does not create a
second static constructor.

```raven
class Widget(name: string) {
    {
        Name = name
    }

    val Name: string { get; }

    static init {
        // type initialization
    }

    finally {
        // finalization
    }
}
```

Classes and structs may declare primary-constructor parameters by adding an
argument list to the type header. The compiler synthesizes an instance
constructor whose signature matches those parameters.

An access modifier between the type name (and any type parameters) and the
primary-constructor parameter list controls the synthesized constructor's
accessibility. The default is `public`:

```raven
class Session internal (token: string) {}

record struct Year private (val Value: int) {
    static func Create(value: int) -> Year => Year(value)
}
```

Constructor accessibility is independent of promoted-property accessibility.
For example, `record struct Year private (val Value: int)` has a private
constructor and a public `Value` property, while
`record struct Year(private val Value: int)` has a public constructor and a
private property. `public`, `internal`, and `private` are valid on every primary
constructor. `protected` is also valid on class and record-class primary
constructors, but is diagnosed on struct and record-struct declarations because
value types cannot be inherited.

For `class` / `struct`, parameter promotion is explicit:

* `val` parameter: promoted to an instance `val` auto-property.
* `var` parameter: promoted to an instance `var` auto-property.
* promoted parameters may specify an access modifier (`public`, `internal`, `protected`, `private`) before `val`/`var` to control synthesized property accessibility (default is `public`).
* no binding keyword: available as a constructor parameter, with private capture storage when needed for member access.
* constructor calls must use invocation syntax (`Foo()`); a standalone type name (`Foo`) is not a value expression.
* within members, an unqualified reference to a captured or promoted parameter
  refers to that primary-constructor value.

```raven
class Person(val name: string, var age: int) {
    func GetName() -> string => name
    func GetAge() -> int => age
}

let person = Person("Ada", 42)
let years = person.GetAge()
```

## Secondary constructors

Without a primary or explicit instance constructor, a non-static class
receives an implicit parameterless constructor. Its [accessibility](classes-and-members.md#constructor-accessibility)
is protected for abstract classes and public for concrete classes.

`init(...)` member declarations are constructor-shape declarations.

* When used alongside the primary model above, they are **secondary constructors**.
* When used without type-header parameters, they are a valid
  alternative syntax for initializing the object.

```raven
class Widget {
    init(name: string) { /* constructor-shape init */ }
    init(name: string, age: int) { /* secondary overload */ }
}
```

A constructor can delegate to another constructor in the same type using
`: self(...)`. Arguments use ordinary constructor overload resolution, including
named and optional arguments. Both `self(...)` and `base(...)` supply constructor
parameter target types to arguments, including collection expressions. Nullable
elements require nullable element types, such as `Node?[]`. The selected constructor runs before the delegating
constructor's body. Instance field and lifecycle initializers run once, in the
constructor that does not delegate through `self`.

Overload resolution considers constructors accessible from the calling
constructor. A `self(...)` initializer can call a private constructor in
the same type. A `base(...)` initializer or primary constructor base call
can select a protected overload even when a private overload would match
the argument types exactly. If only an inaccessible constructor applies,
the compiler reports `RAV0500` at the argument list.

For classes, instance field initializers (including stored-property initializers)
evaluate before the base constructor, following C# initialization order.
On .NET a virtual call from a base constructor observes the derived class's
initialized fields. The experimental neoCLR backend must delay field stores
until the base constructor returns. Code that depends on seeing derived fields
during base construction is therefore not portable yet.
Lifecycle initializer blocks and the constructor body run after base construction.
For value types, implicit `self()` zero-initialization still precedes declared
field initializers. Delegating through `self(...)` does not run initializers twice.


```raven
class Label {
    val Text: string
    init() : self("untitled") {}
    init(text: string) { Text = text }
}
```

Delegation must not form a cycle. Each `self(...)` initializer in the cycle
receives `RAV0376`, even when the constructors are in different parts of a
partial type. A constructor whose delegation chain enters the cycle without
returning to that constructor does not receive this diagnostic.

Static constructors cannot specify
an initializer (`RAV0312`). Initializer arguments cannot use the instance being
initialized (`RAV0377`). The same rules apply to class and struct delegation.

An instance constructor in a class without an explicit constructor initializer calls
the base type's parameterless constructor. This also applies to a primary
constructor without a base argument list and to a synthesized default
constructor. If the base type has no parameterless constructor, compilation
reports an error; supply the required arguments using `init(...): base(...)`
or a primary-constructor base argument list.

## Records

Raven records use C# record semantics as their compatibility reference. Differences
in generated behavior are compiler gaps unless explicitly specified otherwise.
Raven retains its declaration syntax and accessibility conventions. Records
provide value semantics and support three declaration forms:

```raven
record Person(name: string, age: int);        // defaults to record class
record class Person(name: string, age: int);  // explicit record class
record struct Point(x: int, y: int);          // explicit record struct
```

`readonly record struct Point(x: int, y: int)` declares a readonly value type.
Its instance fields and stored properties must be readonly; positional `var`
parameters are rejected. `readonly` does not apply to record classes.

Primary-constructor semantics differ between nominal types and records:

* `class` / `struct`: only `val`/`var` parameters are promoted to properties; parameters without a binding keyword use private capture storage when required by member bodies. Access modifiers on primary-constructor parameters are valid only when the parameter is promoted.
* `record class` / `record struct`: positional parameters are promoted to properties by default (as `val` when no binding keyword is specified, or `var` when `var` is specified). The compiler synthesizes equality, hashing and copying from instance storage, including private fields and auto-property backing fields. Deconstruction describes positional parameters; display describes public readable properties and public fields.

A generated record-class `Equals` overload accepts a nullable reference to the same
record type and returns `false` when that argument is null. Record-struct typed
`Equals` accepts the value type itself. This annotation difference does not introduce
a nullable value wrapper. An explicit typed `Equals` declaration retains its own
parameter annotation instead of receiving a duplicate generated overload.

Record bodies may declare instance fields, stored properties, events and additional
constructors, as well as computed properties and methods. Nonpositional records
are supported. Constructor delegation uses Raven's `: self(...)` syntax:

```raven
record class Person(Name: string, Age: int) {
    init(name: string) : self(name, 0) {}

    val Description: string => Name
}
```

Authored typed `Equals` controls generated object equality and equality operators.
The typed equality method takes one record instance by value. Generic methods
and by-reference overloads do not fill that role. A copy constructor also
takes its record argument by value, so an `init(ref other: R)` overload leaves
the generated copy constructor in place. The same rule applies to a primary
constructor with a `ref` parameter. For a record class, `R?` and `R` have the
same constructor signature. For a record struct, `R?` is a distinct value
type and a constructor taking it is a separate overload.
Open record classes expose virtual typed equality; derived records preserve
derived-state comparison through base-typed references. The generated
`EqualityContract` distinguishes reference-record types and participates in root
hashing, following C#.

Generated equality and hashing use stored instance state, not computed getters.
Copying preserves that state without evaluating getters. Generated `ToString()`
uses C# record formatting (`Person { Name = Ada, Age = 42, Description = Ada }`),
including public computed properties and excluding private storage. Strings are
not quoted and null values print as empty text. On .NET, a non-generic instance
method `func PrintMembers(builder: System.Text.StringBuilder) -> bool` can
customize the member text. Generic overloads and overloads that take the builder
by reference leave the generated method in place.

A positional record can declare its own `Deconstruct` method. The same rule
applies to classes and structs with promoted primary-constructor properties.
An ordinary, non-generic instance method returning `unit` replaces the generated
method when it has one `out` parameter per positional property in declaration
order, with matching types. Parameter names may differ. An overload with a
different output type leaves the positional method available. For a partial
type, the method and primary constructor can appear in separate files in
either order. Two matching user declarations still conflict.

A nonpositional or empty positional record does not acquire a zero-parameter
`Deconstruct` method.

The compatibility work is incremental; see
[record compatibility status](../../compiler/record-inheritance-equality.md)
for outstanding implementation and target gaps.

Outside primary-constructor promotion, parameters are ordinary value/by-ref
parameters and must not use `val`/`var` binding keywords. This applies to
functions, methods, operator declarations, and indexer parameter lists.

```raven
record class Person(name: string, age: int);

let a = Person("Ada", 42)
let b = Person("Ada", 42)

let same = a == b
```

# Properties and events

Raven uses a property-first model. `val` and `var` define the public mutability
contract, while storage is an implementation detail.

## Property kinds

* `val`: publicly read-only after initialization.
* `var`: publicly mutable after initialization.
* Accessors may be omitted when the declaration contract fully defines the
  intended surface.

A shorthand interface property declares an abstract getter for `val` and
abstract get and set accessors for `var`. It has no backing storage.
A shorthand property marked `override` must match an overridable base
accessor for each accessor it supplies. For example, `override var Value: int`
requires both a virtual getter and a virtual setter. See
[override rules](inheritance-and-partial-types.md) for getter-only covariance.

`val` may declare `set`/`init` accessors. A `set` accessor on `val` must
be less accessible than the getter; otherwise Raven reports `RAV0910`.
Within a scope where that setter is accessible, assignment, compound assignment and
increment/decrement invoke it. The public `val` contract remains read-only; setter
accessibility is checked separately from that contract. A `var`
without any writable shape reports `RAV0911`. `init` remains compatible with
public object-initializer assignment.

## Storage properties

Storage properties are declarations without computed implementation:

```raven
val Name: string
var Count: int = 0
```

For storage properties, Raven can infer the property type from an initializer
when the annotation is omitted:

```raven
class Foo {
    val x = 2 // inferred as int
}
```

Without an initializer, a type annotation is required (`RAV0918`).

The compiler synthesizes backing storage. A private `var` without an accessor
list is writable storage even without a declaration initializer; it does not
require a redundant initializer or setter to satisfy `RAV0911`.

Initialization is a separate concern. The `RAV9006` analyzer accepts an initializer
or assignment on every normally completing constructor path. An assignment in
only one overload or one conditional branch is insufficient. Throwing paths do
not produce an instance; early returns do. Assignments in deferred functions or
to another instance do not initialize the current instance. Explicit getter-only
computed properties still require a writable shape when declared `var`.

You can still provide accessors to
refine behavior:

```raven
val Status: OrderStatus { private set; }
var Score: int {
    get => field
    set => field = max(0, value)
}
```

Accessor defaults:

| Contract | Getter | Setter |
| -------- | ------ | ------ |
| `val`    | public | none   |
| `var`    | public | public |

When a storage property declares an accessor list that omits `get`, Raven still
provides the getter required by the `val` or `var` contract. For example,
`val Status: OrderStatus { private set; }` has a public getter and a private
setter. For `var`, writable access is part of the public contract: explicit
`set` and `init` accessors must match the property's accessibility.
Explicit accessor lists are required when the property surface differs from the
default `val`/`var` contract.

## Computed properties

Computed properties provide implementation directly and do not use synthesized
storage unless explicitly needed:

```raven
val FullName: string => first + " " + last
```

## The `init` accessor

`init` permits assignment only during initialization and preserves `val`
semantics:

```raven
val Name: string { init; }
```

Initialization includes inline initializers, constructors (`init(...)`),
initializer blocks, init accessors, and object initializers. Within an instance
constructor, initializer block or init accessor, assignments through the implicit
receiver, `self` or `base` may initialize properties declared on the current type
or its base types. Assignment to another instance remains disallowed. Ordinary
methods, nested lambdas and local functions do not acquire construction-time
permission from an enclosing constructor.

Assignments, compound updates and increment/decrement invoke an accessible init
setter in these construction contexts, including computed setters with side
effects. The same construction rule applies to imported .NET init properties.

An instance `init` accessor can also assign a readonly instance field
declared on its own type, through the implicit receiver or `self`. This
permission does not extend to another instance, a base type's fields,
static fields or getter-only auto-properties.

```raven
class Box {
    private readonly field stored: int

    val Value: int {
        get => stored
        init { self.stored = value }
    }
}
```

A getter-only auto-property can be assigned by its declaring type's
constructor. For a static auto-property, only that type's static
constructor can make the assignment. Neither case adds a setter.

## Reading and writing during an update

A simple assignment can use a setter without a getter. A compound assignment
such as `item.Count += 1` also reads the property. When an update uses
accessors, both the getter and setter must be accessible. The same rule
applies to ordinary prefix and postfix `++` and `--` on properties and indexers.

An indexer that returns a writable reference needs no setter for these
operations. For example, `items[i]++` evaluates the indexer once, stores
the incremented value through that reference and yields the old value.
`++items[i]` yields the new value. Neither form can write through a readonly
reference.

## Input nullability on assignment

Direct and conditional assignment use the same input type. For example,
when assigning `target?.Name = null`, the receiver may skip the write at
runtime. The compiler still checks whether `Name` accepts null.

For imported .NET fields and properties, `AllowNull` permits null as an
input and `DisallowNull` rejects it. These attributes do not change the
type of a read.

## `field` and indexers

Inside storage-property accessors, `field` references the synthesized backing
field. Using `field` outside an accessor reports `RAV0912`; using it in a
property without backing storage reports `RAV0913`. Only the unescaped spelling
has this contextual meaning. `@field` and `` `field` `` bind ordinary identifiers,
including inside an accessor, and do not request synthesized backing storage.

Indexers are a property form using `self[...]` and follow the same `val`/`var`,
`get`/`set`/`init`, and accessibility rules:

```raven
var self[index: int]: string {
    get => items[index]
    set { items[index] = value }
}
```

An indexer override or explicit interface implementation must preserve
`scoped` on a parameter when the corresponding base or interface accessor
requires it. This applies equally to `=>` getters and explicit `get` accessors.

Indexers require element access (`items[index]`), including imported indexers whose
CLI property name is `Item` or another name. That metadata name is not an ordinary
member-access expression: `items.Item` is invalid. Dot completion omits indexers and
offers the element's members after `items[index].`. Ordinary parameterless properties
named `Item` remain accessible by name. Symbol enumeration still exposes indexer
metadata, with `IsIndexer` true and `CanBeReferencedByName` false.

This follows the distinction between property and indexer access in
[C#'s indexer model](https://learn.microsoft.com/en-us/dotnet/csharp/programming-guide/indexers/using-indexers).
The CLI property/accessor representation is unchanged.

## Events

Events let a type notify any registered handlers when something happens,
without knowing which objects are listening.

Events expose a delegate-like member that supports handler subscription via
`+=` and `-=`. An event declaration specifies the `event` keyword, a name, and
the event handler type:

```raven
class Button {
    event Clicked: System.Action;
}
```

A conditional subscription such as `button?.Clicked += MakeHandler()`
evaluates `button` once. If it is null, Raven skips both `MakeHandler()`
and the add accessor. The same rule applies to removal with `-=`. Both
direct and conditional event access reject plain assignment and other
compound operators (`RAV0201`).

A method name used as a handler converts to the declared delegate type.
A nullable annotation permits a null handler but does not change the
delegate constructed for a method. For example, subscribing to an event
of type `System.EventHandler<System.EventArgs>?` creates a
`System.EventHandler<System.EventArgs>` delegate.

### Custom event accessors

Custom events supply `add` and `remove` accessors, which receive the implicit
`value` parameter of the handler type:

```raven
class Button {
    event Clicked: System.Action {
        add { /* register value */ }
        remove { /* unregister value */ }
    }
}
```

### Auto-implemented events

A field-like event in a concrete class normally gets a hidden backing field
and synthesized `add`/`remove` accessors. A [partial event declaration](inheritance-and-partial-types.md)
instead gets its accessors from the implementation part. Auto-events are the only
events whose delegate value can be read or invoked directly. Both operations
are restricted to the declaring type. Reading the value of a custom event
or reading an event from outside its declaring type reports `RAV0201`.

```raven
class Button {
    event Clicked: System.Action? // Events can be null

    func Raise() -> unit {
        Clicked?();
    }
}
```


Interface indexer lookup includes inherited interfaces, with generic arguments
substituted. A more-derived declaration hides an inherited indexer with the same
signature before getter/setter availability is checked: redeclaring a read-only
indexer does not expose the hidden setter. Equally applicable indexers from
unrelated interfaces are ambiguous. This also applies when the receiver is a
type parameter constrained by both interfaces, directly or through a derived
interface. Select a specific interface explicitly to disambiguate the access.

### Assigning through a returned reference

An indexer that returns a writable reference allows assignment through
that reference even without a setter. A compound assignment evaluates
the getter once and writes to the same location. For `??=`, the right
side runs only when the current value is null. A read-only reference
rejects both simple and compound assignment with RAV0131.

For example, on .NET a `Span<int>` provides writable references even when
the binding itself cannot be reassigned.

```raven
let values: System.Span<int> = [40, 2]
values[0] += 2
```

### Expression-bodied indexer emission

A getter-only indexer can put its expression directly on the declaration:
`val self[index: int]: int => index + 40`. Class and struct indexers emit an
ordinary read-only CLI Item property and getter, using the same expression-body
lowering and sequence-point handling as properties. No Runtime Contract option
is needed. Regression validation executes both receiver kinds on modern .NET;
this is not a .NET Framework or NanoFramework execution claim.

An expression-bodied indexer participates in `virtual`, `override` and `final`
validation exactly like an indexer with a getter block. Its overridden getter
identity is retained, so accessing a derived instance through a base reference
dispatches to the derived implementation. A nonvirtual or final base getter
cannot be overridden by changing the derived getter's body spelling.

# neoCLR-only language features

**neoCLR only.** These features require an explicitly selected neoCLR target and
its runtime contracts. .NET remains Raven's primary and default target; ordinary
samples, templates and getting-started instructions continue to target .NET.

This group collects exclusive language capabilities. Shared features remain in
the main reference, with runtime representation explained where it matters.

## Native Self contracts

`Self` in a neoCLR interface describes the concrete type that declares the
conformance, without adding a source generic parameter to the interface:

```raven
module Example

public interface Cloneable {
    func Clone() -> Self
}

public struct Count : Cloneable {
    func Clone() -> Self => self
}
```

Here `Cloneable.Clone` retains a native Self signature, while `Count.Clone`
returns `Count`. Uppercase `Self` is the native type contract; lowercase `self`
is the ordinary instance receiver and is also used on .NET. On .NET, a
user-declared type named `Self` remains an ordinary type, with no native contract.

For classes, Self is anchored to the class declaring conformance. If `Base`
declares `Cloneable`, an inherited `Clone` on `Derived` still returns `Base`.
An override preserves that result. A derived class can explicitly redeclare the
conformance and implement `Cloneable.Clone` with a `Derived` result. Inheriting a
Base-returning member alone does not promise a Derived result to generic callers.

The same rule applies to explicit interface implementations. For example, when
`Derived` redeclares `Cloneable`, `func Cloneable.Clone() -> Self` returns
`Derived`. A `Self` parameter, property or indexer key also refers to the type
declaring conformance.

### Requiring a struct receiver

An interface can require every implementing type to be a struct.

```raven
module Example

public interface ValueContract<E> where Self: struct {}

public interface ReadingContract : ValueContract<int> {}

public struct Reading : ReadingContract {}
```

A class cannot implement either interface. A generic caller with
`where T: ReadingContract` can pass `T` to a function requiring
`where T: struct`. The requirement survives native metadata import
without adding a generic parameter to the interface.

The receiver accepts a single `where Self: struct` clause. Other receiver
constraints and repeated receiver clauses produce RAV0399. On .NET the
receiver clause is unavailable. An explicit type parameter named `Self`
remains an ordinary type parameter on either target.

### Native Self implementation status

**Experimental implementation limits:** semantic analysis enforces these rules,
but the native metadata writer currently rejects inherited-only Self conformance
when validating the derived class. Explicit derived reimplementation has native
signature coverage. Instance dispatch through a generic parameter with only a
nominal interface bound is also currently rejected by the metadata library;
positive generic signature checks do not establish that dispatch capability.
These are implementation gaps, not language restrictions. See the
[validation ledger](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/architecture/target-reconciliation-2026-10.md).

## Associated types

An interface can name a type that each implementation chooses. A caller
can then refer to that choice through the constrained receiver. For example,
`Text` supplies both types required by `Source`. The order of the bindings
does not matter.

```raven
public interface Source {
    type Item
    type Error
}

public struct Text : Source {
    type Error = int
    type Source::Item = string
}
```

Inside the interface, `Self::Item` names its requirement. For a type parameter
`T` constrained to an interface, `T::Item` selects that interface's
binding. The interface can be declared in the same file or imported from
another assembly. If multiple bounds declare `Item`, qualify the owner with
`<T as Contracts.Source>::Item`. In a conformance, use `type Item = string`
when the name is unambiguous or qualify it as above. Missing, duplicate
and conflicting bindings are errors.

The native propagation protocol uses two associated types. Postfix `?`
extracts the value of type `Output` on success and forwards the value of
type `Residual` on failure. The names determine these roles even when the
interface declares `Residual` first.

The current native implementation supports one or two distinct requirements
on a non-generic interface. The declarations have no modifiers, attributes
or default types. These are implementation limits. On .NET, express the
relationship with explicit generic type parameters.

## Intersection types

An intersection type `A & B` describes a value satisfying both constituent types.
Intersection types in value and signature positions are **neoCLR only**; see
[intersection types](type-system.md#intersection-types) for semantics and limits.

.NET continues to accept `where T: A & B` as ordinary conjunctive generic
constraints. That spelling does not introduce a runtime intersection type on .NET.

## Nominal callable declarations

An experimental **neoCLR only** declaration gives a function signature its own
type identity. Two declarations with the same parameters and result can select
different overloads. A lambda uses its expected type to infer parameter types.

```raven
type Adder<T> = (left: T, right: T) -> T where T: Number

let plus: Adder<int> = (left, right) => left + right
let sum = plus(6, 7)
```

A named function or bound method can also supply the expected signature.
A closure that captures the callable retains the bound receiver, so a later
invocation observes changes to that object.

Declare the type at file or module scope. Generic parameters are optional.
Each parameter needs an explicit type and passes by value. Declaration attributes,
default arguments and variadic parameters are currently unsupported.
The nominal value retains its identity when boxed. The constraint `where T: func`
still requires a structural function type. The default .NET target reports
RAV0480 for nominal callable declarations.

## Structural function category constraints

The generic constraint `where T: func` requires a native structural function type
and is **neoCLR only**. See [function types](functions.md) for callable semantics.
Ordinary function declarations, lambdas and function values remain shared language
features, with different runtime representations.

## Related target distinctions

neoCLR code uses [`module` declarations](namespaces-and-imports.md#neoclr-module-declarations)
where .NET code uses `namespace`. The shared parser accepts both spellings, and
qualified lookup and imports are shared; the keyword does not select the target.

Structural unions are shared language features with different runtime
implementations. They are not part of the exclusive feature group.

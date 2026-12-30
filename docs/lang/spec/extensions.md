# Extension members

Extensions provide helper members for an existing receiver type without
modifying the original declaration. The `extension` keyword declares this
construct.

An extension declaration is a namespace-level container that targets a
specific type via a `for` clause. Importing the container brings its members
into scope for lookup.

An extension declaration may omit its identifier, in which case the
compiler synthesizes a private, mangled container name. Public extensions and
extensions imported by name must declare an explicit identifier so the
container can be referenced. Namespace-level extension declarations default to
`internal`; `public` explicitly exports a named extension from the assembly.
Applying `fileprivate` keeps the declaration file-local and mangles the emitted
metadata name even when the source uses an explicit identifier.

Extensions may declare type parameters and generic constraints.
These constraints participate in extension resolution: an extension is
applicable only when its type parameters can be inferred and all declared
constraints are satisfied for the receiver type. Extensions whose constraints
are not met are ignored during member lookup.

Examples:

```raven
extension StringExt for string {
    func ToSlug() -> string => self.Trim().ToLowerInvariant().Replace(" ", "-")
}

import MyApp.StringExt.*
let slug = " Hello World ".ToSlug()
```

```raven
extension for string {
    func IsNullOrWhiteSpace() -> bool => self.Trim().Length == 0
}

let empty = "   ".IsNullOrWhiteSpace()
```

```raven
// Constrained extension: applicable only when the receiver satisfies the constraints.
extension ValueSequenceExt<T> for System.Collections.Generic.IEnumerable<T>
    where T: struct {
    func Sum() -> T { /* ... */ }
}

// If the receiver's element type is not a struct, this extension is ignored during lookup.
```

```raven
// Extension property: participates in member lookup like an instance property.
extension ListIntExt for System.Collections.Generic.List<int> {
    var CountPlusOne: int {
        get => self.Count + 1
        set => self.Add(value)
    }
}

import System.Collections.Generic.*
import MyApp.ListIntExt.*

let items = List<int>()
items.Add(1)

let c = items.CountPlusOne      // invokes getter
items.CountPlusOne = 5          // invokes setter
```

```raven
// Static extension members: accessed through the receiver type when no real static member matches.
extension ListStatics for System.Collections.Generic.List<int> {
    static func Empty() -> System.Collections.Generic.List<int> => System.Collections.Generic.List<int>()
    static DefaultCapacity: int { get => 4 }
}

import System.Collections.Generic.*
import MyApp.ListStatics.*

let empty = List<int>.Empty()
let cap = List<int>.DefaultCapacity
```

Each member inside the body is implicitly an extension member for the receiver
type. Members may be function declarations, computed properties, or instance indexers. The compiler
synthesizes a `self` parameter whose type matches the receiver and passes it as
the first argument whenever the member is invoked. The `self` parameter behaves
like a `val` binding: it cannot be reassigned but may be used to access members
or forwarded to other calls. When an unqualified name resolves to an instance
property of the same extension, the property receives the current `self`.
For example, an instance getter can read its sibling as `Size` or `self.Size`.
A static member has no implicit receiver for that read.

Extension members default to `public`
accessibility and may be marked `internal` to restrict their visibility.
The compiler reports `RAV0332` for `private`, `protected` or `fileprivate`
on an extension member. To limit an extension to one file, put `fileprivate`
on the extension declaration.

### Extension methods


Extension methods add callable helpers to the receiver type. They are declared
inside an `extension` container as function members:

```raven
extension StringExt for string {
    func ToSlug() -> string {
        // inside the body, `self` is a synthesized parameter of type string
        return self.Trim().ToLowerInvariant().Replace(" ", "-")
    }
}
```

The receiver parameter determines which expressions may invoke the extension.
Additional parameters follow the ordinary parameter rules: they may be generic,
optional, `params`, or accept lambdas. Generic receiver parameters are
substituted during method type inference, so helpers like `Where<T>(this
IEnumerable<T>, Func<T, bool>)` become available to Raven code as soon as the
appropriate namespace is imported.

#### Partial explicit type arguments

When calling a generic method (including extension methods), Raven permits supplying **only the trailing type arguments** that cannot be inferred.

* The receiver's type is inferred from the call-site receiver expression.
* Any remaining type parameters are inferred from the provided arguments.
* Explicit type arguments provided at the call site are **right-aligned** with the method's type parameter list.

The same rule applies to a [target-typed call](invocations.md) such as
`.Make<string>(21, "a")`. When the expected type provides a static
`Make<T, U>(value: T, tag: U)`, the explicit argument fixes `U` to
`string` and the value supplies `int` for `T`.

```raven
import System.Console.*
import System.Collections.Generic.*

let items = List<int>()
items.Add(1)
items.Add(2)

extension MyEnumerableExt<T> for System.Collections.Generic.IEnumerable<T> {
    func CountItems<B>(arg: T) -> B {
        return default(B)
    }
}

// T is inferred from the receiver (`IEnumerable<int>`), while B is specified explicitly.
let count2 = items.CountItems<double>(2)
WriteLine(count2)

// The fully specified form is still valid.
let count3 = items.CountItems<int, double>(2)
WriteLine(count3)
```

If the supplied explicit type arguments do not match the method's trailing type parameters (or if inference cannot determine the remaining parameters), overload resolution fails and a diagnostic is reported.

Extension methods participate in lookup through the same `import` mechanism used
for types. Importing a namespace brings every extension method declared on the
static types within that namespace into scope. A child namespace requires its
own import. A named lookup matches the extension member's name independently
of its containing type's name. Importing a specific static type
exposes only the extensions declared on that type. Metadata extensions contained
in referenced assemblies, such as `System.Linq.Enumerable`, and Raven-authored
extensions are surfaced uniformly by binding, so source and metadata callers see
the same candidates.

Extension classification is determined per member rather than per container.
This matters for mixed extension containers and imported metadata. A single
extension container may therefore contribute both:

* classic instance extension members, which participate in instance-style
  extension lookup and behave like ordinary extension methods/properties, and
* static extension members, which participate only in static member lookup on
  the receiver type.

Invoking an extension uses method-style member access. When `expr.Member(...)`
fails to resolve to an instance member, Raven gathers the in-scope extension
methods whose receiver parameter is compatible with `expr`. Eligible extensions
join overload resolution alongside instance members; if both an instance member
and an extension are applicable, the instance member wins. Once overload
resolution selects an extension, the receiver is passed as the leading argument
to its underlying static method.

Because extension methods are ordinary `static` methods, accessibility rules and
diagnostics mirror those for other members. Missing imports or inaccessible
extensions produce the same `RAV1xxx` diagnostics emitted for ordinary method
lookups. Lambdas supplied to extension method parameters participate in the same
delegate inference as other calls; Raven replays the lambda for each candidate
signature until one succeeds.

### Extension properties

Extension properties participate in member lookup alongside methods. When a
property access such as `expr.Member` fails to bind to an instance property,
Raven considers imported extension properties whose synthesized `self`
parameter can accept the receiver. Successful binding rewrites the access to
call the accessor extension method (for example, `get_Member(self)`), and
assignments translate to setter invocations that pass both `self` and the
assigned value. Overload resolution prefers instance properties over
extensions, mirroring the method rules. Extension properties are accessor-only:
they cannot declare backing storage, and both accessors must be implemented
with bodies or expression clauses.

In a generic extension, each accessor binds the receiver and property type
using its own type parameters. An `async get` follows the same return-type
rules as an ordinary async getter. For example, on .NET a property declared
as `Task<int>` can return an awaited integer from its getter.

```raven
extension ListExt for List<int> {
    var CountPlusOne: int {
        get => self.Count + 1
        set => self.Add(value)
    }
}
```

### Static extension members

Extensions may also declare `static` methods and properties. Static extension
members are associated with the receiver type and are accessed through static
member lookup (`Type.Member`) or by importing the target type (`import
Type.*`). When binding a static member access, the compiler first resolves real
static members on the type; if no match is found, it searches in-scope extension
containers whose receiver type is compatible with the target type. Receiver
compatibility follows the same implicit conversion and nullability rules used
for extension methods, so constructed and nested types participate normally.
Static extension members do not synthesize `self` and are emitted as ordinary
static members on the extension container. Binding classifies them separately
from classic extension methods even when they live in the same extension
container. As a result, a mixed container may expose `value.Member(...)`-style
instance extensions and `Type.Member(...)`-style static extensions at the same
time without forcing one model onto the other.

Pipeline syntax is documented in [Pipe expressions](pipe-expressions.md).

#### Static operators

An in-scope extension can declare unary and binary operators. The extension
declares the receiver type. All parameters of the operator are explicit
operands, so the receiver type can appear on the right of a binary expression.

```raven
class Number(val Value: int) { }

extension NumberOps for Number {
    static func +(left: int, right: Number) -> Number => Number(left + right.Value)
    static func -(value: Number) -> Number => Number(-value.Value)
}

let answer = 45 + -Number(3)
```

### Extension indexers

A final array `params` parameter accepts expanded arguments or an explicit array.
Applicable normal-form overloads are preferred over expanded forms. Expanded calls
construct the ordinary parameter array; fixed overloads need no such array.
This uses existing parameter metadata and collection lowering, with no additional
Runtime Contract setting or extension-specific runtime representation.


Instance extension indexers use the existing indexer syntax inside an extension:

```raven
import System.*
import System.Collections.Generic.*

public extension ListAccess<T> for List<T> {
    var self[index: Index]: T {
        get => self[index.GetOffset(self.Count)]
        set { self[index.GetOffset(self.Count)] = value }
    }
    val self[range: Range]: int => range.GetOffsetAndLength(self.Count).Item2
}
```

An applicable instance indexer takes precedence, including a read-only instance
indexer during assignment. Otherwise lookup considers in-scope extension
indexers, infers their generic receiver arguments, and converts the index
arguments. Equally applicable extension candidates produce an ambiguity
diagnostic. A write requires an accessible setter. The receiver is passed by
value; this does not supply ref-receiver mutation for structs. Static extension
indexers are not supported and produce a modifier diagnostic.

When a read has no applicable indexer, RAV0022 lists the distinct parameter
signatures of accessible instance and in-scope extension indexers. RAV0021
reports a receiver with no readable indexers. An extension receiver is
not an index argument.

Getter-only arrow bodies and accessor blocks are supported. A compound assignment
captures the extension receiver and index arguments once, in source order, before
invoking the getter, evaluating the right-hand side, and invoking the setter.

The semantic API reports a `PropertySymbol` with `IsIndexer` and
`IsExtensionProperty`. Its `Parameters` collection contains only the index arguments. Operations
use the existing element-access operation and expose that same indexer symbol.
This requires no new syntax node, operation kind, keyword, or TextMate token.
Editor consumers use the shared semantic APIs for lookup and symbol presentation.

On .NET these are static `get_Item`/`set_Item` accessor methods with a leading
receiver parameter. Extension type parameters become accessor method type
parameters. They are not CLR instance properties on the receiver. Metadata import
reconstructs each overload using generic arity, receiver/index signature, and
value type, keeping `Index` and `Range` overloads distinct. Runtime Contract
configuration and ordinary .NET target selection are unchanged. Modern .NET
source/import execution is covered by `ExtensionIndexerCodeGenTests`; this does
not establish .NET Framework, NanoFramework, or neoCLR native execution support.

### Explicit .NET extension attributes (.NET only)

A static method with a receiver parameter and
`System.Runtime.CompilerServices.ExtensionAttribute` is also recognized as an
extension method. When emitted, its containing type receives the extension
attribute required by C# consumers, including when the method is in another
partial declaration. An explicitly supplied container attribute is preserved
without adding a duplicate. Ordinary methods in the same container remain
ordinary static methods.
These explicitly attributed methods retain ordinary lexical access to their
containing static class, including its private helpers. The attribute does not
grant access to private members of the receiver type.

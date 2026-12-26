# Namespaces, modules, imports, and aliases

Namespaces organize types and functions and prevent names from colliding.
Imports make those names shorter to use, while aliases provide a different
local name when that improves clarity or resolves a conflict.

For the primary .NET target, use a file-scoped `namespace` when all declarations
in a file belong together:

```raven
namespace Foo

// Members here
```

The namespace name may contain several dot-separated parts, such as
`Acme.Payments.Models`.

Simple type names and leading relative namespace names follow the enclosing
namespace hierarchy. A dotted declaration such as `App.Syntax.Internal` can refer
to a type in `App.Syntax` without importing that parent namespace. At each lexical
scope, direct types and that scope's imports are considered before more distant
namespace scopes; a global type does not hide a nearer enclosing type or import.
Once a qualified namespace segment has been selected, its remaining segments are
resolved within that namespace rather than by searching its parents.

A function inside a namespace block belongs to that namespace even when
the same file contains executable statements. Outside the block, qualify
the call or bring the function into scope with an import. A file-local
function may have the same name and signature.

```raven
namespace Helpers {
    public func Value() -> int => 42
}

func Value() -> int => 7
let local = Value()          // 7
let other = Helpers.Value()  // 42
```

## neoCLR module declarations

neoCLR uses `module` declarations where .NET code uses `namespace` declarations:

```raven
module Acme.Payments.Models

public class Payment { }
```

Module paths use the same dot-separated names, qualified lookup, imports and
aliases as namespaces. Both file-scoped and block-scoped forms are recognized;
for example, `module Acme.Payments.Models { public class Payment { } }`.

This is a target-facing declaration distinction, not a separate import syntax.
The shared parser accepts both keywords, and neoCLR also treats declarations
spelled `namespace` as logical modules. The `module` spelling does not itself
select the compilation target. It introduces neither module-private visibility
nor re-export syntax. Existing .NET samples continue to use `namespace`.

## Imports

An `import` makes the members of a namespace available without repeating the
qualified namespace name:

```raven
namespace Foo

import System.*
import System.Collections.*

// Members here
```

An import can select an open generic type by its number of type parameters.
Use `<>` for one parameter, `<,>` for two, and one additional comma for
each further parameter. Supply the actual types at the use site.

```raven
import System.Collections.Generic.Dictionary<,>

let resolved = typeof(Dictionary<int, string>)
```

The empty slots select a definition. A missing type still produces an
invalid import diagnostic. Lookup uses each identifier's value, so backticks
around a namespace segment do not become part of the metadata name.

For a simple type receiver such as `Task.Run`, a nongeneric type is preferred over
same-name generic types in the same declaring scope. Metadata declaration order
does not change that choice. Explicit type arguments such as `Task<int>` still
select the generic type; local variables, parameters and aliases keep their
normal precedence.

For an unparameterized type name, a generic declaration in one imported
namespace does not make a nongeneric match in another namespace ambiguous.
Two distinct nongeneric matches still require qualification or an alias.
Import order does not break the tie.

Imports make existing names available; they do not create a new name. The
wildcard may also be applied to a type name to bring its static members
and nested types into scope:

```raven
import System.Math.*

let pi = PI
```

Enum members are constants and participate in type-member imports. A wildcard
type import such as `import System.AttributeTargets.*` brings all enum members
into unqualified value scope, and an individual import such as
`import System.AttributeTargets.Delegate` brings that single member into scope.
An individual enum-member import is deliberate and follows the existing
precedence rules for specific imports.

Extension methods defined on imported types are also brought into scope. This
enables consuming .NET helpers such as `System.Linq.Enumerable.Where` or
`System.MemoryExtensions.AsSpan` directly from Raven source:

```raven
import System.Collections.Generic.*
import System.Linq.*

let odds = List<int>()
odds.Add(1)
odds.Add(3)
let filtered = odds.Where(value => value % 2 == 1)
```

Raven exposes `Where` as an instance-style call even though .NET declares it as
a static extension method. The receiver becomes the method's first argument.

### Import order and scope

Import directives appear at the beginning of a compilation unit or namespace and
simply make existing namespaces or types available. They do not introduce new
names. To bind a custom name, use an `alias` directive. All imports for a given
scope must come before any alias directives or member declarations. Placing an
import directive after an alias or member in the same scope is a compile-time
error (`RAV1005`).

An import belongs to the scope that syntactically contains it. Compilation-unit
imports are visible to declarations in that compilation unit, including
declarations inside a file-scoped namespace. Imports inside a block-scoped
namespace are visible only inside that namespace declaration and its nested
declarations; they are not visible to sibling namespace declarations.
File-scoped namespace imports participate in the same file namespace context as
compilation-unit imports. For clarity, style guidance recommends placing imports
and aliases after the file-scoped namespace declaration, but imports before the
file-scoped namespace declaration are also part of the file's namespace context.

### Project-wide imports

Project builds include a generated prelude source file. The prelude uses a
top-level `global` block. Global blocks are top-level constructs whose supported
`import` entries are processed early during binding as compilation-wide imports:

```raven
global {
    import System.*
    import System.Collections.*
    import System.Collections.Generic.*
    import System.IO.*
    import System.Linq.*
    import System.Net.Http.*
    import System.Threading.*
    import System.Threading.Tasks.*
    import System.Result.*
    import System.Optional.*
}
```

The imports in this generated file participate in ordinary import lookup for
the project. Global imports are hoisted, but they still use ordinary namespace
and type import binding rules. Namespace imports are the preferred project-file
shape. Type-scope imports such as `System.Result.*` and direct nested-case
imports such as `System.Result.Ok` require the imported type or nested type to
be available to the compilation; they are supported, but are best reserved for
stable library/prelude cases.

The standard `Result` and `Optional` case imports make `Ok`, `Error`,
`Some`, and `None` available by simple name in project code. User-defined union
cases are not automatically available as simple names; use a qualified case
name, target-typed member syntax, or an explicit wildcard type import such as
`import FridgeError.*`.

Project SDKs supply implicit imports as evaluated MSBuild `Import` items.
Projects can disable SDK-supplied items with `ImplicitImports=disable`, add
their own items, or remove an item contributed by the SDK. `ImplicitUsings` and
`GeneratePreludeImports` remain compatibility aliases when `ImplicitImports`
is not set.

```xml
<PropertyGroup>
  <ImplicitImports>enable</ImplicitImports>
</PropertyGroup>

<ItemGroup>
  <Import Include="SuperheroApp.Models" />
  <Import Include="System.Console" Static="True" />
  <Import Include="System.DateTime" Alias="DT" />
  <Import Remove="System.Net.Http" />
</ItemGroup>
```

The first two included items generate import entries in the global prelude
block; the alias item generates a project-wide alias from the generated prelude
file. The removal uses ordinary MSBuild item semantics and can remove an import
declared earlier by the selected SDK. Within an `ItemGroup`, `Import` is an item
name rather than MSBuild's project-level `<Import Project="..." />` element.
Repeating an import that is already supplied globally is redundant and may be
reported as a hidden diagnostic with an editor fix to remove the local import.

## Aliases

The `alias` directive assigns an alternative name to a fully qualified
**namespace**, type, static member, or to type expressions such as tuples.

```raven
alias IO = System.IO
alias SB = System.Text.StringBuilder
alias PrintLine = System.Console.WriteLine
alias Pair = (x: int, y: int)
alias Flag = bool
alias Text = string

let sb = SB()
PrintLine("Hi")
let tmp = IO.Path.GetTempPath()
```

An alias changes the name used to refer to a symbol, not its member contract.
Reference-field kinds, property index parameters, accessor associations and
logical module identity remain those of the aliased target.

Aliasing a method binds a specific overload. Multiple directives using the
same alias name may appear to alias additional overloads, forming an overload
set.

Predefined types may be aliased directly. The supported built-in alias targets
are `bool`, `char`, `int`, `long`, `float`, `double`, `string`, and `unit`
(spelled `unit` or `()`). Raven has no `void`; the `unit` type is used instead
(see [implementation notes](dotnet-implementation.md#unit-type)). If the alias
target is invalid, the compiler emits diagnostic `RAV2020`.

Aliases require fully qualified names for namespaces, types, and members to
avoid ambiguity; type expressions are written directly. Alias directives may
appear at the top of a file or inside a namespace but must follow all import
directives and precede any declarations or statements. An alias directive that
appears after a member declaration produces diagnostic `RAV1006`.

## Block-scoped namespaces

You may define multiple namespaces (including nested) in one file using
block scopes:

```raven
// Members in the global namespace

namespace A1 {
    import System.*
    import System.IO.*

    // Members here

    namespace B1 {
        // Members here
    }
}

namespace A.B {
    // Members here
}
```

The outermost undeclared namespace is the **global namespace**.

## Namespace members in referenced libraries

Namespace functions and constants retain their namespace-level source projection
when imported from a Raven library. Their CLI container carries
`System.Runtime.CompilerServices.TopLevelAttribute`. The emitter resolves that marker
from supplied reference metadata before considering host runtime types, so an
alternative target can provide its own declaration without loading it into the host.
CLI targets must provide the marker to preserve this metadata projection; its absence
currently leaves the container unmarked rather than producing a dedicated diagnostic.

Wildcard imports and completion use the marked container's accessible static members.
Imported functions and constants do not require source syntax to appear in completion.
A class merely named `NamespaceMembers` is not sufficient. Existing namespace-member
and namespace-member-import options still control this projection. This uses ordinary
CLI custom attributes and static members; it does not change the CLR instruction set.

## Namespace documentation

Leading `///` comments document file-scoped and block-scoped namespace declarations:

```raven
/// Tools for working with application settings.
namespace Example.Settings

public class Settings { }
```

Comments on declarations of the same namespace merge in compilation source order.
A comment on `Example.Settings` belongs to that namespace, not the implicit
`Example` parent. `GetDeclaredSymbol(...).GetDocumentationComment()` exposes the
merged content; a new compilation snapshot reads its own comments. Namespace
comments use the existing Markdown/XML documentation formats and trivia grammar.

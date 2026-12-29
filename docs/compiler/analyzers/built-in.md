# Built-in analyzers

Raven ships a core analyzer set with the compiler and publishes recommended
naming and style rules in `Raven.Analyzers`. Analyzer diagnostics do not
change whether a program is valid Raven. They form a policy layer over the
language: keep the defaults, promote selected rules to errors, lower their
severity, or disable them to suit the project.

This differs from a compiler error. A compiler error means the program has no
valid meaning or cannot be emitted. An analyzer warning means Raven understands
the program but has identified a convention, likely mistake, or maintainability
concern.

The **Implement missing interface members** action groups the compiler
diagnostics on one type declaration. It generates method, property and
indexer stubs in source order, preserving static modifiers and generic
constraints. If two contracts produce identical stub text, the action
inserts it once. The generated bodies throw `System.NotImplementedException`
until replaced with the implementation.

The **Suppress with pragma** action inserts a directive above the
reported line, preserving indentation and the local line ending. If the
preceding line already contains a standalone `#pragma warning disable-next-line`
or its `// raven pragma warning disable-next-line` equivalent, the action
adds the ID there so earlier IDs still apply. An empty ID list or `*`
already covers every suppressible warning. Errors and unreachable code
(`RAV0162`) are excluded.

The unsafe extraction rule (`RAV9037`) recognizes the top-level types
`System.Optional<T>` and `System.Result<T, E>`. It checks partial extraction
methods and postfix `!` when it unwraps a carrier. Nullable suppression,
safe fallback methods and nested types with matching names are excluded.
The warning names the actual failure case, including legacy `Error`.

The redundant accessor rule (`RAV9020`) suggests removing a plain getter
on a `val` property or indexer, or a plain getter and setter on a `var`
declaration. The fix deletes the entire accessor list. Comments inside its
braces suppress the suggestion and the corresponding refactoring. Comments
outside the braces stay in place and do not suppress the suggestion.

Returned-value checks follow conditional and match branch results into their
consuming expressions, including expression-bodied members and lambdas. A value
used this way is not discarded for `RAV9034` or `RAV9026`. Async task warnings
still distinguish the callable’s result from an unawaited task in its body.

For `RAV9033`, returning a disposable local transfers responsibility for
disposal to the caller. An implicit return of the local, including
`(resource)`, has the same effect as `return resource`. A trailing value in
a `unit` body does not transfer ownership. Returning a different object
leaves the original local subject to the check.

The opt-in `RAV9004` check suggests changing `var` to `let` only when
the change is safe for the entire declaration. For example, a later write
to `y` in `var x = 1, y = 2` also rules out a suggestion for `x` because
the two variables share a keyword. Passing a variable by `ref` or `out`
or capturing it in a nested function or lambda prevents the suggestion.
Each nested function and lambda has its own check for local declarations.

For `RAV9014`, replacing `FirstOrDefault()` with `FirstOrNone()` changes
only the name. The `OrError` action preserves existing arguments and adds
a placeholder factory, reusing a trailing comma when present. Replace
the placeholder with the error appropriate for the caller.

The inferred return type fix (`RAV9001`) uses the declaration identifier
reported by the analyzer. A suggestion on a nested function applies only
to that function, even if its enclosing method also lacks a return type.

For string concatenations, `RAV9021` highlights the outermost chain that
needs interpolation. In `text += "Hello " + name` the suggestion applies
to `"Hello " + name` alone. `RAV9022` marks the individual `+` between two
operands that can be merged into literal text.

The fixes and selection refactoring share one rewrite. Only string additions
are flattened, so `1 + 2 + "a"` becomes `"${1 + 2}a"`. Named constants contribute
their values. Literal dollar signs are escaped and braces stay unchanged.
The action is withheld when a comment or directive lies inside the edit.

The opt-in member checks protect interface implementations while checking
other overloads independently. The private suggestion (`RAV9016`) checks for
uses outside the declaring type across all source files, including calls
through delegate fields and constructed generic types. The static suggestion
(`RAV9017`) treats access through `self`, `base` or an implicit receiver as
instance use. Reading `other.Value` through a parameter alone does not require
the current instance, even when the parameter has the same type.
The static fix inserts the keyword after access modifiers and before other
modifiers. The private fix replaces the entire access modifier, including
`private protected` and `protected internal`. It skips compound modifiers
with intervening comments or directives.

When suggestions are enabled, `RAV9010` and `RAV9011` check the declared
cases of the union before proposing a shorter form. For example, a local
with type `Shape` can use `.Circle(2)` for the case `Shape.Circle(2)`.
A static factory such as `Shape.Create()` is left alone, even when it
returns `Shape`. The two fixes require the original and replacement text
stored by the analyzer. If the current source no longer matches the original
declaration or case expression, the editor skips the edit. Diagnostic message
arguments describe types and are never inserted as replacement source.

The unused import check (`RAV9031`) considers wildcard namespace imports
in the compilation unit and each namespace. Calls through an extension
receiver count as uses of its declaring namespace. For example, on .NET
`items.Count()` can depend on `import System.Linq.*` while the fully
qualified call `System.Linq.Enumerable.Count(items)` does not. Imports
of namespaces declared in other source files are also checked.
The single and bulk fixes preserve unrelated text on the same line.
Bulk removal uses the supplied diagnostics for the current document,
including imports in nested namespaces. It deduplicates spans and applies
one edit without rerunning the analyzer.

Unused local and parameter checks (`RAV9027` and `RAV9030`) count the
receiver and index in `items[index] = value` as reads. A compound assignment
such as `count += 1` reads the previous value. A plain assignment to
`count` alone does not. Each lambda owns its declarations. A reference to
an inner binding does not count as a read of a shadowed outer binding.

Unused property and method checks (`RAV9018` and `RAV9019`) consider references
from all files in the compilation even when reporting on one file. A call
through `Box<int>` counts as a use of the corresponding member on `Box<T>`.
Interface implementations are exempt. If an interface declares `Run(x: int)`,
a separate overload `Run<T>(x: int)` still needs its own use.
The unused property action removes a whole line only when no other text
shares it. Removing the last property collapses the type body to `{}`
only when the rest of the body contains whitespace alone.

## Configure a rule

Set severity by diagnostic ID in the nearest `.editorconfig`:

```ini
[*.rvn]
# Require explicit handling of a discarded tail value.
dotnet_diagnostic.RAV9034.severity = error

# Do not enforce the preference for Result over throw.
dotnet_diagnostic.RAV9013.severity = none
```

For an opt-in core rule, first add its analyzer type to
`RavenEnabledAnalyzers` in the project file. For a disabled-by-default rule in
`Raven.Analyzers`, an explicit non-`default` severity activates that rule.

Use another section for legacy `.rav` files when a project contains them:

```ini
[*.rav]
dotnet_diagnostic.RAV9034.severity = none
```

Common values are `error`, `warning`, `info`, `hidden`, and `none`. `default`
restores the level in the table below. See
[Analyzer configuration](configuration.md) for project-wide analyzer
participation, source suppression, and the opt-in full returned-value mode.

## Analyzer reference

“Severity” means the descriptor severity before any `.editorconfig`, project,
or command-line override. Analyzers are grouped by kind, and each analyzer has
its own participation default. Raven enables correctness and safety checks in
the core set by default. Install `Raven.Analyzers` to add the recommended
policy layer. The full returned-value mode extends `RAV9034` to bare calls and
member accesses.

### Core compiler analyzers

| Kind | ID | Participation | Severity | Rule |
| --- | --- | --- | --- | --- |
| Typing | `RAV9001` | Opt-in | Info | Add an inferred return type annotation. |
| Typing | `RAV9003` | Default | Warning | Make an event delegate nullable when the event can be empty. |
| Typing | `RAV9004` | Opt-in | Warning | Use `let` when a local declared with `var` is never reassigned. |
| Initialization | `RAV9006` | Default | Warning | Initialize a property in storage or on every normal constructor path. |
| Typing | `RAV9012` | Opt-in | Info | Prefer `Optional<T>` or `Result<T, E>` over nullable domain flow. A scoped code fix can rewrite simple local null-guarded flow to an `Optional` pattern. |
| Error handling | `RAV9013` | Opt-in | Warning | Prefer `Result<T, E>` over `throw` for expected failure. |
| Error handling | `RAV9014` | Opt-in | Warning | Prefer Raven's `Optional`/`Result` LINQ alternatives where applicable. |
| Typing | `RAV9015` | Default | Warning | Replace `== null` or `!= null`, which may invoke user-defined equality, with an identity-based `is null` or `is not null` check. Neither form refines the checked storage. This is a safety transformation, not a preference over pattern bindings or `Optional<T>`. |
| Design | `RAV9016` | Opt-in | Info | Make an unexposed member private. |
| Design | `RAV9017` | Opt-in | Info | Make a method static when it does not use instance data. |
| Usage | `RAV9018` | Opt-in | Warning | Remove or use a property that is never referenced. |
| Usage | `RAV9019` | Opt-in | Warning | Remove or invoke a method that is never referenced. |
| Immutability | `RAV9026` | Default | Warning | Use the new value returned by an immutable collection operation. |
| Usage | `RAV9027` | Default | Warning | Remove or use an unused local value. |
| Usage | `RAV9030` | Opt-in | Warning | Remove or use an unused parameter. |
| Usage | `RAV9031` | Default | Hidden | Remove an unused import directive. |
| Initialization | `RAV9032` | Default | Warning | Initialize a field in storage or on every normal constructor path. |
| Usage | `RAV9033` | Default | Warning | Dispose a disposable value before leaving its scope. |
| Usage | `RAV9034` | Default | Warning | Make an unused expression result explicit. This includes unhandled System.Result and System.Optional carriers, value-forming expressions and a non-`unit` tail value in a `unit` callable; full mode also checks bare calls and member accesses. |
| Error handling | `RAV9037` | Default | Warning | Avoid partial `Optional` and `Result` extraction with `Unwrap`, `UnwrapOrThrow`, `UnwrapError`, or `Expect`; handle both cases explicitly. |
| Usage | `RAV9038` | Default | Warning | Await an ignored task-returning call, handle its task, or explicitly discard it with `_ =`. |

### Recommended analyzer package

Add a `PackageReference` to `Raven.Analyzers`. NuGet exposes its assembly
through `analyzers/dotnet`, which Raven's project system loads automatically.

| Kind | ID | Participation | Severity | Rule |
| --- | --- | --- | --- | --- |
| Naming | `RAV9023` | Opt-in | Warning | Follow Raven's constructor-parameter naming convention. |
| Style | `RAV9028` | Opt-in | Warning | Remove an unnecessary trailing separator. |
| Style | `RAV9035` | Opt-in | Info | Prefer `let` over `val` for immutable lexical bindings. |
| Style | `RAV9036` | Default | Info | Prefer `loop` over `while true` for an unconditional loop. |
| Style | `RAV1051` | Opt-in | Warning | Prefer a newline between declarations. |

### Macro-fragment references

The unused-variable analyzers count caller locals and parameters referenced by
macro-reported Raven fragments. They resolve those references through the
compiler's macro-fragment semantic model. This includes a local whose only use
is inside a fragment, such as a JSON macro interpolation.

The macro must report its embedded Raven regions; arbitrary token text is not
treated as a semantic reference. `UnusedLocalAnalyzerTests` covers a caller local
read through a reported expression fragment.

## Choosing a policy

Raven's defaults are recommendations, not a single mandatory programming
style. For example, all of the following are legitimate project choices:

- keep `RAV9034` as a warning to make ambiguous tail discards visible;
- promote it to an error in a codebase that requires explicit value flow;
- disable it in a codebase that primarily uses explicit returns or intentionally
  permits discarded expression results;
- enable full returned-value handling only where every returned member value
  must be handled.

Prefer committing `.editorconfig` with the project so command-line builds and
the Raven language server present the same policy to every contributor.

For nullable code, `RAV9012` expresses Raven's configurable preference for
`Optional<T>` or `Result<T, E>` in domain flow. `RAV9015` has a narrower purpose:
it makes an existing equality-based null check strict so user-defined equality
is not involved. It does not make the checked value non-null in either branch.
The language still recommends explicit pattern bindings and matches as the
first teaching model. See
[Nullability and absence](../../lang/nullability.md).

When `Optional<T>` and the nullable conversion are in scope, the RAV9012
local rewrite can turn `if text != null` into
`if maybeText is .Some(let text)`. A declaration pattern such as
`text is string name` becomes `maybeText is .Some(string name)`.
The leading dot resolves the case from the value being matched. No
separate case import is necessary. The action preserves intervening
statements and leaves the else branch intact. It skips the combined edit
when it detects a conflicting name, a reference outside the guarded
scope, a write to the captured local, or a comment in the guard that
would be lost. The type-only edit remains available separately.

## Definite member initialization

`RAV9006` (stored properties) and `RAV9032` (private explicit fields) check normal
constructor completion. All constructor overloads must initialize the current
instance's member, accounting for branches, early returns, loops, exceptions,
finally blocks and lifecycle initialization. A primary initializer block only
contributes to the primary constructor. Assignments inside deferred lambdas/local
functions or through another receiver do not satisfy this check.

The analysis uses public semantic operations and match-exhaustiveness queries.
It is conservative for indirect helper calls, aliases of `self`, and arbitrary
jumps: these do not prove initialization. This is distinct from `RAV0911`, which
checks a property's writable shape rather than whether its storage is initialized.

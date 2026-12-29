# Completion Service

The `CompletionService` provides code completion items for the editor.
It queries the syntax tree and semantic model to suggest tokens and symbols
that are valid at a given position.

## Usage

```csharp
var service = new CompletionService();
var items = service.GetCompletions(compilation, syntaxTree, position);
```

Each returned `CompletionItem` describes a text snippet that can be inserted
at the requested position. Generic types and methods display their type parameters
(for example `Func<T, TResult>` and `Create<T>`), and declarations with different
generic arities remain separate completion entries. Type insertion uses the bare
identifier; method insertion retains the existing call parentheses. Overloads with
the same name and generic arity remain grouped.

At the start of an initializer or assignment, accepting a value suggestion
inserts it at the caret and preserves the operator. The binder includes
functions declared in the current block, including local functions in an
implicit entry point, even when there are no other local declarations.
In `let values: int[42] = `,
the length belongs to the array type. It does not contribute a suggestion
for the value. The same applies to later assignments. A direct `null`
alternative in a union can contribute a suggestion, but a `null` nested in
an array element type cannot supply a value for the whole array.

Attribute name completion filters on the text before the caret and replaces
the entire identifier under it. For example, accepting `Obsolete` at
`[System.Obs|cure]` produces `[System.Obsolete]`. The qualifier stays intact.
Typing part of the `Attribute` suffix still matches the full type name.
For a positional argument, binding and completion use the same constructor
parameter lookup. Named assignments do not advance the position. When
constructors disagree on a type but exactly one enum type occurs at that
position, a leading dot can target that enum. For example, with overloads
taking `string` and `System.DayOfWeek`, `.Fr` offers `Friday`. Two different
enum types leave the target ambiguous.

Import and ordinary symbol completions escape names using the parse options of
the file being edited. For example, a type named `char` is inserted as `@char`
when `EnableCharKeyword` is on and as `char` when it is off. The declaring
file's options do not control insertion. Names requiring backticks retain them.

For qualified imports, the prefix ends at the caret and the replacement
covers the entire identifier. With the caret at the bar in
`import Library.Ch|aff`, choosing `Choice` produces `import Library.Choice`.
A missing identifier gets an empty replacement span. The import lookup
accepts tabs after `import` and keeps the wildcard separate from symbol
names, including a declaration literally named `__import_wildcard`.

Qualified aliases use the same caret rule. In
`alias Area = System.Math.Ab|wrong`, the prefix `Ab` matches `Abs`
and the replacement covers `Abwrong`. Aliases can suggest methods.
Imports from a type offer nested types and constants, plus the wildcard
when it matches the prefix. Unresolved qualified directives do not
offer global names.

Import and contextual lookup both check explicit type arguments on a
qualified name. For example, `System.Collections.Generic.List<int>`
selects the one-parameter type. Neither `System<int>` nor
`System.Environment<int>` supplies an import receiver. For ordinary member
access, a value already resolved in scope takes precedence over a type
with the same name. When recovering a type parameter, lookup continues
through enclosing declarations until it finds the matching name.

Unqualified expression prefixes also include visible namespaces, so `Syste` can
complete to `System` before choosing a namespace member.

## Pipe targets

Editing the stage name in `source |> Wr|ong()` uses the prefix `Wr`
and replaces only `Wrong`. The caret marker here is the second vertical
bar. Existing arguments stay intact. Identifiers inside arguments retain
their ordinary completion context.

A function must accept the receiver as its first argument. Generic targets
remain candidates until binding can infer their type arguments. Extension
methods use receiver lookup. A writable property can be a bare stage and
uses its setter input nullability, as in assignment. Calling a stage with
parentheses excludes a property assignment.

## Receiver and member lookup

Completion uses the semantic model's symbol type rules. Constructors
contribute their containing type and lambdas contribute their delegate
type when available. Conditional access uses the binder's lookup type.
For `Optional<T>` and `Result<T, E>` that is the non-nullable payload
type. An incomplete type argument list does not supply a payload.

Both `.` and `?.` match the prefix before the caret and replace the
whole identifier when editing a name. At the start of the name they
insert at the caret. For a call, the method return type takes precedence
over any argument type. Calls returning `unit` or `void` contribute no
members even when only their result type is available. An unresolved
receiver does not trigger a global symbol search.

Receiver lookup asks the semantic model for symbol information and
visible values at the identifier. A local from a completed nested block
cannot supply the receiver type. Loop variables and pattern bindings use
the same scope rules as semantic queries. A macro fragment checks its
own locals before consulting the authored context.

For postfix `!`, completion uses the semantic result of the unwrap before
falling back to the operand type. In an incomplete `return default!.`,
the enclosing declaration can supply the missing target type.

Instance lookup visits the receiver and its base classes before interfaces.
It keeps the first occurrence of each symbol across these paths. Property
patterns consider accessible fields and parameterless properties with
accessible getters. Dotted and nested paths use the same receiver type.
For example, `Item.Si|wrong: _` and `Item: { Si|wrong: _ }` both search
the type of `Item` for names beginning with `Si`. Accepting a suggestion
replaces `Siwrong`. A missing intermediate member stops the lookup.

In an assignment to a property declared in another file, completion
reads its type annotation using the declaring tree's semantic model.
This keeps target-typed enum suggestions available across files.

Extension methods on `object` or a bare type parameter require a typed
prefix before they appear.

## Caret and fallback behavior

The synchronous and asynchronous APIs use the same keyword fallback when
semantic setup or completion fails. For example, an editor may submit a
tree from a newer document snapshot than the compilation. An explicitly
canceled asynchronous request still propagates cancellation.

The caret determines whether the user is in comment or literal text,
where fallback offers no items. Lookup may use an earlier token across
whitespace, but a fallback edit after whitespace inserts at the caret.
Within an identifier, fallback filters on the prefix up to the caret
and replaces the whole identifier. The metrics include the failure type
and time spent attempting the failed stage as well as producing fallback
items.

## Macro names and arguments

Completing a freestanding macro name replaces the name and keeps the existing
`!`, arguments and body. In type-member and namespace declaration syntax,
the suggested macro must support the corresponding invocation target.
After a bare `#`, completion supplies the brackets and places the caret
inside the parentheses when the attached macro accepts arguments.

Parameter names supplement ordinary suggestions. Selecting `Dialect` at
`query!(Di|alect: "sql")` leaves the colon, spacing and value intact.
Selecting it at `query!(Di|)` inserts `Dialect: `. A name used by another
argument stays unavailable, even when editing a duplicate.

## Macro fragment completion

Completion uses the smallest reported region containing the caret, including
the end of the region. It parses the reported expression, statement, type,
pattern, member declaration or block in authored source coordinates. At most
16 nested expression macros are followed. An inner local replaces an outer
local with the same case-sensitive name and retains its position in the
list. Distinct inner names follow the outer names.

When a nested macro owns the text at the caret and reports no Raven fragment,
its completion provider receives the nested invocation. Name resolution
still uses the outer invocation in the original syntax tree.

## Current coverage snapshots
- After a dot, the provider filters static, instance and extension members
  for the receiver, including qualified names and `self`. Member and pipe
  completion check the declaring extension as well as the member. A public
  member of a `fileprivate` extension is visible only in its declaring file.
- Pipe target completion is receiver-aware: after `|>` or in the following identifier, completion filters in-scope functions/static methods by first-parameter compatibility with the piped value and also includes applicable extension methods. The language server registers `>` as a trigger character so typing a pipe operator can open the completion list.
- For `goto`, both providers walk the [label scope](../../lang/spec/jumps-and-labels.md)
  used by the binder. They include forward labels across blocks in the
  same function-like body and skip nested functions. Keyword labels keep
  their escape on insertion. For both labels and `self`, editing inside
  the name filters by the prefix before the caret and replaces the whole name.
- Import and alias directives surface namespace/type symbols from the binder and respect partial prefixes, with separate handling for alias targets and alias identifiers.【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L280-L401】
- Literal completions are inferred from the target type of assignments or initializer expressions (including union and null literals), so only literals valid for the target type are offered.【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L144-L201】
- The current keyword list is intentionally small (control-flow and declaration basics plus literals), meaning most reserved/contextual keywords are not suggested by completion.【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L664-L676】

## Opportunities to expand syntax support
- Broaden keyword offerings to include the remaining reserved/contextual tokens defined in `Tokens.xml` (e.g., declaration keywords like `func`, `enum`, `union`, `struct`, `class`, control-flow keywords like `match`, `try`/`catch`/`finally`, `await`, `yield`, and modifiers such as `public`, `private`, `async`, `override`).【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L664-L676】【F:src/Raven.CodeAnalysis/Syntax/Tokens.xml†L4-L72】 Context-aware filtering (statement vs declaration positions) would reduce noise while making completions align with the language spec.
- Offer pattern-oriented suggestions (e.g., `when` guards, `is`/`as` operators, `default`, `typeof`) when the caret is inside match arms or comparison patterns, leveraging the keyword set already tokenized by the lexer.【F:src/Raven.CodeAnalysis/Syntax/Tokens.xml†L45-L52】
- Support object initializer property suggestions, which is currently stubbed out; wiring this path would surface settable properties for the constructed type inside initializer braces.【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L469-L494】
- Restore attribute type completions so users see attribute names (with the `Attribute` suffix trimmed) when typing inside attribute lists.【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L496-L520】
- Provide declaration-intent completions after modifiers (e.g., after `public` suggest `class`, `func`, `struct`, `extension`) using the token set from the lexer to accelerate top-level authoring.【F:src/Raven.CodeAnalysis/Syntax/Tokens.xml†L15-L72】

## Opportunities to expand symbol support
- Within invocation argument lists, suggest named arguments derived from the target method or constructor parameters to reduce errors when calling APIs with multiple optional parameters. No such path exists today in the provider.
- When constructing objects, include accessible constructors directly (with signatures) or suggest factory patterns (static `Create` methods) to help users pick the right overload, complementing the existing `new` keyword completions that only surface instantiable types.【F:src/Raven.CodeAnalysis/CompletionProvider.cs†L403-L420】

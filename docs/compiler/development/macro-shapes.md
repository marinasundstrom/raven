# Macro source shapes: existing and future candidates

This developer inventory records macro application shapes and separates current
carrier support from future design candidates. It is not a commitment to add
the proposed forms. The numbering follows the design discussion; “declaration
form” in Form 1 is distinguished from the structured declaration carriers below.

See the [carrier syntax design](../../lang/proposals/macros/carrier-syntax-extensions.md)
for parsing and carrier details, and the
[macro authoring guide](../../macro-authoring.md) for implementation contracts.
Examples use illustrative macro names, not necessarily available library macros.

## Status overview

| Form | Source shape | Status |
| --- | --- | --- |
| 1. Declaration form | `<macro>! <expr>` | Existing expression-header syntax; a dedicated declaration interpretation is a future candidate. |
| 2. Statement/block form | `<macro>! <expr> { <content> }` | Existing expression-header carrier with a token body. |
| 3. Invocation form | `<macro>!(<parameter>)` | Existing parenthesized invocation carrier. |
| 4. Binding form | `<macro>! <identifier> = <expr>` | Future candidate for an explicit binding carrier and binding semantics. |
| 5. Clause-like macro | `func Test(value: int) requires! <expr> { ... }` | Existing clause on a block-bodied method. |
| Function-like declaration | `<macro>! <identifier>(<parameters>) -> <type> { <content> }` | Existing structured declaration carrier. |
| Type-like declaration | `<macro>! <identifier> : <base-types> { <content> }` | Existing structured declaration carrier. |

“Existing” describes the source carrier. The resolved macro must accept that
carrier and produce syntax valid at the application’s grammar position. A
surface shape alone does not define expansion behavior or introduce symbols.

## Valid and candidate positions

Position describes where the complete application occurs, independently of its
input shape. **Existing** means the carrier supports that position;
**candidate** means a placement to evaluate, not accepted macro syntax;
**—** means no placement is proposed here.

| Form | Expression | Statement | Member/declaration | Type | Pattern | Function-header clause |
| --- | --- | --- | --- | --- | --- | --- |
| 1. `<macro>! <expr>` | Existing | Existing | Candidate for a new declaration meaning; see ambiguity below | — | — | — |
| 2. `<macro>! <expr> { ... }` | Existing | Existing | — | — | — | — |
| 3. `<macro>!(<parameter>)` | Existing | Existing | Existing | Candidate | Candidate | — |
| 4. `<macro>! <identifier> = <expr>` | — | Candidate for local binding | Candidate for field/property-like binding | — | — | — |
| 5. `requires! <expr>` after a method signature | — | — | — | — | — | Existing |
| Function-like declaration | — | — | Existing | — | — | — |
| Type-like declaration | — | — | Existing | — | — | — |

An **expression position** includes an initializer, argument, or returned
expression. A **statement position** includes a function/block body and global
statement positions where Raven permits them. A **member/declaration position**
is a compilation-unit, namespace, or type-member boundary, subject to the
expanded declaration being legal in that container. Local function-like or
type-like macro declarations are not implied by member support.

A **type position** is a type annotation or type argument; a **pattern
position** is a pattern within matching syntax. A type-like declaration
introduces a declaration rather than occupying a type position. Type and pattern placement for Form 3 is proposed in the carrier syntax
design, but is not implemented.

A **function-header clause position** follows the method signature and
its constraints, immediately before the method body. See the
[macro specification](../../lang/spec/macros.md) for parsing rules.
Whether other callable declarations should accept such clauses remains open.

At a declaration boundary, `<macro>! <identifier>` (with or without a body)
can already select a structured declaration carrier when the remaining tokens
fit a declaration header. This is not expression-header support in member
position. For example, `marker! GeneratedMember` is declaration-shaped there;
use `process!(operation)` to express an invocation with that input explicitly.

## Existing shapes

### Form 1: declaration form / expression header

```text
<macro>! <expr>
```

The compiler already supports this spelling as an expression-header carrier:

```raven
func Process(value: int) -> int => transform! value + 1
```

It supplies one ordinary Raven expression without a parenthesized argument
list. Calling it a “declaration form” does not make it a declaration: current
expression-header support is for expression and statement positions. Any new
declaration meaning or placement for this shape needs a separate design.

### Form 2: statement/block form

```text
<macro>! <expr> {
    <content>
}
```

```raven
guard! value > 0 {
    report failure
}
```

The header is an ordinary Raven expression. The braces carry a lossless macro
token body, which the macro may interpret as Raven fragments or a private DSL.
They do not automatically establish ordinary Raven block semantics. This
carrier can also appear in an expression position when the macro supports it.

### Form 3: invocation form

```text
<macro>!(<parameter>)
```

```raven
let result = transform!(value)
```

This existing carrier supplies parenthesized arguments to an explicitly marked
macro invocation. Here `<parameter>` denotes the caller-supplied argument;
multiple positional or named arguments are supported according to the macro's
input contract. Expression, statement, and member/declaration placement depend
on the macro's permitted expansion target. Type and pattern positions remain
future candidates in the carrier syntax design.

### Function-like declaration

```raven
consumer! Handle(message: Message) -> Result {
    handle message
}
```

The identifier, declaration parameters, and optional return type form a
structured declaration header. These parameters belong to the declaration
being introduced; they are not arguments passed to the macro implementation.

### Type-like declaration

```raven
service! Repository<T> : IRepository<T> {
    repository members
}
```

The structured header can carry type parameters, a parameter list, base types,
and constraints. Function-like and type-like declarations share the declaration
carrier model and must expand into compatible members at their declaration
boundary.

Raw token bodies such as `Name! { content }` and the combination
`Name!(arguments) { content }` also exist.

## Future candidates

### Form 4: binding form

```text
<macro>! <identifier> = <expr>
```

```raven
resource! connection = OpenConnection()
```

This candidate gives the macro an explicit binding name and initializer.
Decisions remain open about declaration versus assignment, mutability, scope,
type inference, initializer evaluation, and any cleanup or lifetime behavior.
An assignment-shaped expression accepted as an expression header would not,
by itself, establish this binding contract.

### Form 5. Method clause

```raven
class Orders {
    func Test(value: int)
        requires! value > 1 && value < 10 {
    }
}
```

The braces belong to `Test`. The attached macro receives the expression
`value > 1 && value < 10`. Attributes expand first, followed by clauses in
source order. Each clause sees the effective declaration produced so far.

A typed parameter such as `ExpressionSyntax<bool>` requires an implicit
conversion to the requested type. The compiler checks the expression in
the authored method scope using a lazily created compilation with attached
macro expansion disabled. This makes method parameters and sibling methods
available without recursively requesting the replacement under construction.
Binding diagnostics point to the original expression. An existing binding
error stops conversion checking so it does not produce a second type error.

[MethodClauseMacroTests](../../../test/Raven.CodeAnalysis.Tests/Macros/MethodClauseMacroTests.cs)
covers expansion order, scope and diagnostic spans.

## Implementation follow-up

Before promoting a candidate to existing support, define its grammar position,
carrier and input contract, expansion target, symbol and scope behavior, and
diagnostics for incomplete or ambiguous input. Evaluate semantic APIs, editor
support, and TextMate coverage together with focused parser and semantic tests.

Current expression-header and structured declaration coverage is in
[`FreestandingMacroParsingTests`](../../../test/Raven.CodeAnalysis.Tests/Syntax/FreestandingMacroParsingTests.cs);
expression-header input binding is covered by
[`FreestandingMacroSemanticTests`](../../../test/Raven.CodeAnalysis.Tests/Semantics/Macros/FreestandingMacroSemanticTests.cs).

# Bang syntax and macro resolution

Raven reserves macro-shaped bang forms for macro syntax. Scope lookup does not
reinterpret a macro-shaped form as an ordinary postfix operator expression.
This avoids ambiguity as more macro carrier styles are introduced.

| Form | Meaning |
| --- | --- |
| `!value` | Ordinary prefix operator, including `![...]`; there is no special mutable collection marker. |
| Bare `value!` | Postfix nullable suppression or carrier unwrap. |
| `foo!(args)` | Macro invocation syntax, not suppression followed by invocation. |
| `foo![items]` | Reserved macro sequence syntax, not suppression followed by indexing. The macro sequence carrier is not implemented yet. |
| `foo! { ... }` and other macro carriers | Macro syntax, subject to the carrier and containing-position rules. |
| `foo?(args)` | Conditional invocation. |
| `foo?[index]` | Conditional element access. |
| `(foo!)(args)` | Explicit suppression/unwrap, then ordinary invocation. |
| `(foo!)[index]` | Explicit suppression/unwrap, then ordinary indexing. |
| `foo!.Member` | Suppression/unwrap, then ordinary member access. |

The distinction is syntactic. A nullable local variable, parameter or member named
`foo` does not make `foo!(args)` or `foo![items]` an ordinary value expression.
Use conditional access to skip the operation when the receiver is null, or
parenthesize the explicitly unwrapped/suppressed value to select ordinary access.
The bang must be immediately adjacent to the macro name: whitespace or comments
between the name and `!` prevent macro recognition. Thus `if !foo()` is an
ordinary conditional with a negated call, while `if! foo()` is a macro candidate.
The same rule applies to ordinary and qualified names, using the final token of
the name. Whitespace after an attached bang is governed by the carrier rules.
A separated bang follows ordinary expression grammar; this does not guarantee
that the resulting expression is semantically valid.

Postfix `!` retains its existing semantics: suppression for nullable references,
value extraction for nullable value types, and unwrap-or-fail for propagation
carriers. Parentheses change the syntax grouping, not these semantics. An invalid
ordinary call or index reports an ordinary diagnostic; it does not fall back to
macro expansion. An unknown, shadowed or unsupported macro-shaped invocation
likewise does not fall back to ordinary postfix access.

## Attached method clauses

The method clause parser uses the freestanding parser’s adjacency check
before it consumes the bang. For example, `requires! quantity > 0` may
introduce a clause, while `requires ! quantity > 0` cannot. A comment
before the bang has the same effect as a space. For qualified names the
check uses the final token. The method retains its opening brace even
when recovery supplies a missing operand in the clause expression.

## Operand-dependent value semantics

Syntax classification does not choose the meaning of a value operator. Binding
uses the operand type after parsing:

| Operand | Standalone `expr?` | `expr!` |
| --- | --- | --- |
| Nullable reference | Nullability alone does not enable propagation. | Suppresses the nullable warning; inserts no runtime null check. |
| Nullable value type | Nullability alone does not enable propagation. | Extracts the value; on .NET, throws `InvalidOperationException` when absent. |
| `Optional<T>` | Extracts `Some`; returns `None` from a compatible enclosing carrier context when absent. | Extracts `Some`; fails when absent. |
| `Result<T, E>` | Extracts `Ok`; propagates the failure through a compatible enclosing carrier context. | Extracts `Ok`; fails on failure. |

Standalone propagation requires compatible `IPropagatable` contracts on the
operand and enclosing return type. Custom carriers use that contract too.
Carrier `!` needs no carrier-returning enclosing context; on .NET its failure
throws `InvalidOperationException`, without rethrowing the residual.

Conditional access (`?.`, `?(...)`, `?[...]`) is distinct from standalone `?`.
Nullable receivers skip access when null; `Optional` and `Result` lift access over
the success payload and retain absence/failure. Custom propagation carriers use
the propagation behavior defined in the
[propagation specification](../../lang/spec/async-and-error-propagation.md).
Parentheses in `(expr!)(...)` and `(expr!)[...]` preserve whichever nullable or
carrier semantics the operand requires; they only disambiguate the following
call or index from macro syntax.

## Position and scope

Syntax position still determines which macro carriers are permitted and what
output they can produce. Declaration-shaped invocations must resolve to macros
valid in that declaration position. Expression and statement carriers retain
their respective output requirements.

Scope participates in resolving the selected name within those rules, including
existing macro imports, aliases and shadowing. It does not change the syntactic
category. A parsed macro-shaped candidate is not permission to execute a provider
before macro name and carrier validation succeed.

Shared compiler resolution must give compilation, cold symbol/type/operation
queries, macro-expansion queries, highlighting and signature help the same answer.
IDE layers must not independently reinterpret a rejected macro as value access.
This rule is shared by .NET and neoCLR.

## Future macro styles and porting

Every new macro style must specify its carrier syntax and permitted positions.
In particular, future sequence carriers can use `Name![items]` without changing
ordinary value-indexing precedence: ordinary explicit unwrap/index access is
already written `(value!)[index]`.

During C# porting, translate `array![index]` to `(array!)[index]` and nullable
delegate `callback!(args)` to `(callback!)(args)` where the intent is an asserted
non-null value operation. Do not replace these with conditional access unless
skipping the operation is the intended behavior. Bare suppression and ordinary
member access need no added parentheses for this distinction.

Existing runtime tests cover conditional delegate invocation and null/non-null
conditional array indexing. A direct compiler analysis probe also accepts both
conditional forms and both parenthesized explicit-suppression forms. Macro-style
indexing remains reserved; these statements do not claim that sequence macros
are implemented.

## Open design: names and position-specific ambiguity

The adjacency rule is a lexical prerequisite, not a complete macro-name policy.
It does not establish that every reserved word or contextual keyword is a valid
macro name in every position. Existing ordinary-language productions can remain
unambiguous from their context; macro recognition must respect those productions.

Before expanding macro carrier styles, define:

- which reserved words or contextual keywords, if any, are prohibited as macro
  names;
- where keyword-shaped names may be accepted and which ordinary productions take
  precedence in those positions;
- how each carrier's lookahead distinguishes it from ordinary expressions,
  declarations, and operators;
- diagnostics for a syntactically plausible macro candidate whose name or carrier
  is not permitted in that position.

These are deferred design questions, not new restrictions introduced by the
current porting work. Future decisions should preserve the established
`if !foo()` versus `if! foo()` distinction and must not depend on executing a
macro provider to determine the syntactic category.

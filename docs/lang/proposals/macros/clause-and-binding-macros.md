# Clause and binding forms for Raven macros

**Status** — Design proposal. The invocation syntax and signatures below illustrate proposed compiler support. The three macro names and their behaviors are choices a library author makes.

## What should the caller be able to say?

**Reject an invalid order before reserving stock.** A reader can see the condition alongside the method signature. If the quantity is zero, the reservation never runs.

```raven
class Orders {
    func Place(quantity: int)
        requires! quantity > 0
    {
        ReserveStock(quantity)
    }
}
```

**Open an archive only if the caller asks for a preview.** Creating the local is cheap. The first read of `archive.Value` opens the archive, and a second read reuses it.

```raven
lazy! archive: Archive = OpenArchive(path)
if showPreview {
    ShowPreview(archive.Value)
}
```

**Print a receipt only if the lookup succeeds.** On success, the next statement sees the receipt. On failure, the enclosing function returns the lookup error before printing anything.

```raven
func PrintReceipt(id: int) -> Result<int, LookupError> {
    attempt! receipt = FindReceipt(id)
    Print(receipt)
    return Ok(receipt.Total)
}
```

The order example changes a method that already exists. The archive and receipt examples occupy a statement position and expand to ordinary local declarations. Both have a name and initializer, yet they evaluate that initializer at different times. That difference belongs in the library implementation.

## What the compiler supplies

| Invocation | Application | Inputs to the author | Contribution |
| --- | --- | --- | --- |
| `requires! condition` on a method | Attached | Authored condition, target method, current method after earlier rewrites | Replace the current method |
| `lazy! name: T = expr` in a block | Freestanding | Binding name, type syntax, initializer syntax | One local declaration |
| `attempt! name = expr` in a block | Freestanding | Binding name, optional type syntax, initializer syntax | One local declaration |

Keep the existing compact declaration and class provider as two ways to express the same contract. In the pairs below, choose either definition when packaging a macro. Both use Raven. Imports and the ordinary compiler-plugin assembly marker are omitted. The named construction helpers belong to the example library. Their input and output are described alongside each pair. A helper should construct syntax from the supplied nodes so that the compiler can trace references and diagnostics back to the caller. [Existing authoring model](../../../macro-authoring.md)

### A method clause — `requires!`

The method parser owns the clause and its boundary. In `requires! quantity > 0 { ReserveStock(quantity) }`, the opening brace starts the method body, even on the same line. Parse the condition as an ordinary expression in method-header scope. Parameters such as `quantity` are already in scope. Locals declared inside the body come later.

For the first implementation, admit an attached expression-header macro on a block-bodied method. The compact signature identifies the attachment with `on`; the existing carrier attribute selects the expression header. Applying this combination to a method clause is proposed. It opts the definition into this spelling. An attribute-only macro keeps its existing applicability.

**Compact macro**

```raven
[MacroAlias("requires")]
[MacroCarrier(MacroCarrierKinds.ExpressionHeader, MacroBodyRequirement.None)]
public macro Requires(
    condition: ExpressionSyntax,
    on method: MethodDeclarationSyntax,
    context: AttachedMacroContext
) {
    replace PrependGuard(context.CurrentDeclaration, condition)
}
```

**Class provider**

```raven
public class RequiresMacro : IMacroDefinition {
    val Name: string => "requires"
    val CarrierKinds: MacroCarrierKinds => MacroCarrierKinds.ExpressionHeader
    val BodyRequirement: MacroBodyRequirement => MacroBodyRequirement.None

    func Expand(
        condition: ExpressionSyntax,
        method: MethodDeclarationSyntax,
        context: AttachedMacroContext
    ) -> MacroExpansionResult {
        return MacroExpansionResult.FromReplacement(
            PrependGuard(context.CurrentDeclaration, condition))
    }
}
```

The typed method parameter restricts the target. The helper edits the current declaration so it preserves earlier transformations. It takes the existing method body, inserts the guard as the first statement, and returns the updated method. The condition subtree comes from the clause. For the order example the effective body is:

```raven
{
    if !(quantity > 0) {
        throw System.ArgumentException("Order precondition failed.")
    }
    ReserveStock(quantity)
}
```

This example chooses an exception and a message. Another library could use the same clause form for logging or attach metadata. With two such clauses processed in source order, the second prepend puts its guard first at runtime. Document and test that consequence. A library promising first-written-first-checked guards would need to implement ordered insertion.

### A deferred local — `lazy!`

Introduce one structured input, provisionally named `MacroBindingSyntax`. It exposes `Identifier`, optional `Type`, and `Initializer`. The identifier retains its authored location and the initializer is an expression tree. A parameter of this type selects the binding form in either authoring style.

**Compact macro**

```raven
[MacroAlias("lazy")]
public macro Lazy(binding: MacroBindingSyntax) -> StatementSyntax {
    expand MakeLazyLocal(binding)
}
```

**Class provider**

```raven
public class LazyMacro : IMacroDefinition {
    val Name: string => "lazy"
    val InvocationTargets: MacroInvocationTargets => MacroInvocationTargets.Statement

    func Expand(binding: MacroBindingSyntax) -> StatementSyntax {
        return MakeLazyLocal(binding)
    }
}
```

For the archive example, `MakeLazyLocal` emits:

```raven
let archive = System.Lazy<Archive>(() => OpenArchive(path))
```

The helper places the authored identifier on the local, the authored type in the generic type argument, and the initializer inside the lambda. Here the annotation names the value produced on demand. The local itself has type `System.Lazy<Archive>`, and callers explicitly use `.Value`. For this minimal library example, require the type annotation and diagnose its omission at the binding. Other binding macros can accept an inferred type. Neither parsing nor macro expansion opens the archive.

### A local on the success path — `attempt!`

The author receives exactly the same binding input. This implementation preserves the initializer as an expression, wraps it with Raven’s propagation operator, and uses the result to initialize an ordinary local. Raven already supports this underlying operation. [Result propagation sample](../../../../samples/result-and-options/result-propagation-basic.rav)

**Compact macro**

```raven
[MacroAlias("attempt")]
public macro Attempt(binding: MacroBindingSyntax) -> StatementSyntax {
    expand MakePropagatingLocal(binding)
}
```

**Class provider**

```raven
public class AttemptMacro : IMacroDefinition {
    val Name: string => "attempt"
    val InvocationTargets: MacroInvocationTargets => MacroInvocationTargets.Statement

    func Expand(binding: MacroBindingSyntax) -> StatementSyntax {
        return MakePropagatingLocal(binding)
    }
}
```

For the receipt example, `MakePropagatingLocal` emits:

```raven
let receipt = FindReceipt(id)?
```

Wrap the entire initializer subtree, including a compound expression if one was supplied. Copy an optional annotation onto the local so it constrains the success value. The call runs once. Ordinary propagation rules check whether the enclosing function can return the error. Ordinary local binding makes `receipt` visible to `Print(receipt)`. This macro can ship with a single-statement result. A future macro that needs multiple sibling statements would justify a separate proposal for statement-list expansion.

## Compiler changes and acceptance criteria

1. **Deliver the clause through both authoring paths.** Retain the authored clause on the method syntax, even for an unknown macro. Reuse expression parsing with the method parser controlling the body boundary. Generalize the attachment site in `AttachedMacroContext`, which currently assumes an attribute. Preserve the original and current declarations. In provider parameter classification, distinguish an expression input from the declaration target. Today the attached-target check can claim a syntax parameter before the expression check. Verify that both definitions receive the condition and method in their respective slots. [Invocation parser](../../../../src/Raven.CodeAnalysis/Syntax/InternalSyntax/Parser/Parsers/MacroInvocationSyntaxParser.cs) · [Attached context](../../../../src/Raven.CodeAnalysis/Macros/AttachedMacroContext.cs) · [Provider parameter classification](../../../../src/Raven.CodeAnalysis/Macros/MethodMacroFacts.cs)
2. **Add the binding input to the existing definition and parameter model.** In statement position, recognize `name! identifier [: Type] = expression` before an expression header. Make the decision from tokens so an unresolved name has the same tree. Reserve that spelling for a binding. A macro accepting a parenthesized argument can receive an assignment through that form where assignment expressions are legal. Preserve incomplete input such as `attempt! receipt =` with a missing initializer. Both authoring paths should infer the same carrier from the same parameter role. [Definition descriptor](../../../../src/Raven.CodeAnalysis/Macros/MacroDefinitionDescriptor.cs)
3. **Verify observable behavior and source identity.** Run each example twice, once against each provider package. On an invalid order, stock stays unchanged. For the archive, count zero opens when preview is skipped and one after two successful reads. For the receipt, check one lookup on both paths, the same error on failure, and a typed local on success. Use Go to Definition and Rename from the later reference to verify that the effective local maps to the authored identifier. Report an invalid condition or incompatible initializer at its authored expression. Completion in an unfinished clause should still offer method parameters.
4. **Preserve existing forms.** Exercise an attribute attachment alongside a clause on the same method. Confirm that a freestanding expression header can still own its trailing token body. Keep per-form input mapping inside the existing normalized definition where needed. Additional declaration clauses, a new context hierarchy, sequence carriers, and ordered prologue contributions can be evaluated against separate examples.

Start with the method clause. It tests an existing expression carrier and an existing attached rewrite at one new grammar position. Follow with the binding carrier and its two contrasting evaluation behaviors. The resulting authoring contract is small enough to judge by reading the six definitions above.

Related designs: [macro application model](application-model.md), [carrier syntax shapes](carrier-syntax-extensions.md), [clause-position issue](https://github.com/marinasundstrom/raven/issues/1236), and [binding-shaped issue](https://github.com/marinasundstrom/raven/issues/1254).

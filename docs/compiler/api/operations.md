# Operations API

The operations API exposes a tree of semantic nodes between the binder's
`BoundNode` graph and the syntax tree. Its contracts follow Roslyn's `IOperation`
model, with Raven's unprefixed interface names: `Operation`, `ArgumentOperation`,
`BinaryOperation`, and so on. Concrete classes use an `Implementation` suffix
(for example, `ArgumentOperationImplementation`); abstract bases use `Base`
(`OperationBase`, `SymbolReferenceOperationBase<TSymbol>`, `LoopOperationBase`).
Unmapped semantic shapes fall back to `SimpleOperationImplementation` with
`OperationKind.None`.

This is a breaking API rename: replace `IOperation` with `Operation` and each
`I…Operation` interface with its unprefixed name. Consumers should use the public
interfaces; concrete implementations remain internal. Code deriving from the
public abstract base must now derive from `OperationBase`. Operation properties,
including analyzer context `Operation`, keep their names. Behavior and target
selection are unchanged.

---

## Concepts

- **Operation** – An immutable semantic node backed by an `OperationBase`
  implementation. Each operation knows the `SemanticModel` that created it, its
  originating syntax, and the value `Type` (if any).
- **OperationKind** – An enum that categorizes each concrete operation. Kinds
  follow Roslyn's naming where possible so existing analyzers can be ported.
- **Implicit operations** – Operations synthesized by the compiler rather than
  appearing directly in source. The `IsImplicit` flag distinguishes them from
  syntax-backed operations.

Operations form a tree rooted at the syntax node that produced them. The tree is
constructed lazily—child operations are only realized when they are accessed.
Each operation caches the typed symbol information from the corresponding bound
node (such as referenced locals, methods, or properties) and reuses
`SemanticModel.GetOperation` to populate children on demand.

For conditionals, conditional access, invocations, arguments and await
expressions, reading a typed child property initializes the same children as
`ChildOperations`. For example, `call.Arguments[0].Parent` is the call even
before a visitor traverses it. Instance receivers precede arguments in traversal.
When an await operation is projected with only enclosing syntax, its awaiter
symbols remain available and its syntax-dependent operand is absent.

Array and indexer access, stack allocation, indexes and ranges also establish
parent links on typed child access. In a range such as `..^1`, `Left` is null
and `Right` is the only child. Written endpoints appear in source order.
When only enclosing syntax is available, index and range operations retain
their kind and type and expose no syntax-derived operands.

For object creation, constructor arguments precede the optional initializer.
When the syntax and bound entry counts agree, each initializer entry points
to its own source syntax, including bare expressions. If binding skipped
entries, the operation uses the individual bound node's syntax when available
and falls back to the initializer. This avoids assigning an unrelated entry's
source span during error recovery.

Typed access to initializer entries, assignments and `with` children also
establishes their parent links. A `with` operation projected with only enclosing
syntax still exposes its bound members, with no receiver or value children.

For loops, tuples, locks, try statements, catch clauses and try expressions,
typed child properties and traversal share the same parented operations.
A `for` loop visits the collection, optional pattern and body in that order.
A try statement visits the body, catch clauses in source order and optional
finally block. When projected with only enclosing syntax, these operations
omit syntax-dependent children. Bound metadata such as the iteration element
type and try expression result constructors remains available.

Lambda bodies, union case arguments, switch children and operands of
`is`, logical, constant and comparison patterns establish parent links
on typed access. Prefix and postfix match expressions and match statements
share the same traversal order. The input comes first, followed by all
patterns, written guards and arm results, each group in source order.
If the syntax and bound arm counts differ, results come from the syntax
arms to avoid associating a result with the wrong arm.

`ComparisonPatternOperation.OperatorKind` reports a token kind even when
the factory receives only enclosing syntax. For example, `>=` always returns
`SyntaxKind.GreaterThanOrEqualsToken`.

For composite patterns, the typed child properties and traversal return
the same parented operations. A declaration's `Designator` appears once
in `ChildOperations`, including when the syntax already supplies the capture.
Property patterns visit the optional designator before the subpatterns.
Dictionary patterns visit the optional designator, then all keys, then all
subpatterns. Keys and subpatterns retain their respective source order.

### Operation classification

The factory unwraps internal required-result and nullable-value nodes
before choosing an operation. At collection comprehension syntax, a
spread wrapping the comprehension exposes the comprehension itself.
Ordinary spread elements retain their own operation. Typed access to a
spread expression, dictionary entry or comprehension child establishes its
parent before traversal. Comprehensions expose the source, an optional
filter and the selector. Dictionary comprehensions expose the key selector
before the value selector. An absent filter contributes no child.

Field, property and method references use the same classification for
ordinary and pointer access. Array allocation retains
`OperationKind.ArrayCreation` and the array type even when the syntax
cannot supply the single length argument required by `ArrayCreationOperation`.
When that argument is available, reading `Length` establishes its parent
and returns the same operation as traversal.

### Await, try, and propagation

Standalone postfix `?` wraps the complete `await` or `try` expression in the
syntax and operation trees. `await Foo()?` exposes an `PropagationOperation`
whose operand is an `AwaitOperation`; `try Foo()?` exposes an
`PropagationOperation` whose operand is an `TryExpressionOperation`.
The prefix nodes retain their own types: an awaited carrier for `await`, and
`Result<T, Exception>` for `try`. The propagation node has the success payload
type. `SemanticModel.GetTypeInfo` and `GetOperation` expose these distinctions
without requiring diagnostics to be requested first. Explicit parentheses can
instead keep propagation inside the operand, as in `await (Foo()?)`.

### Walking and rewriting

`OperationVisitor` and `OperationVisitor<TResult>` call `Accept` on each
node. `OperationBase.Accept` selects a typed `Visit{Kind}` hook by operation
kind and checks its interface. For example, `VisitBreak` and
`VisitBreakExpression` both take a `BreakOperation`. An unknown kind or
a node lacking the expected interface goes directly to `DefaultVisit`.

The default hooks call `DefaultVisit`, which visits children in order.
Override a hook on `OperationWalker` and call its base implementation to
keep walking the subtree. The internal rewriter inherits the same generic
dispatch and returns the original node after visiting its children.

Run `dotnet run --project tools/OperationGenerator` from the repository root
after adding operation kinds. Commit both generated visitor files. The tool
uses `OperationKind.cs` and a shared mapping for exceptional contract names.
The compiler build script also runs this generator.

`LiteralOperation.Value` and `ConstantPatternOperation.ConstantValue` are
nullable. A null payload can represent a null constant in a valid operation.

## Retrieving operations

Use `SemanticModel.GetOperation` to obtain the operation that corresponds to a
syntax node:

```raven
import System.Linq.*
import Raven.CodeAnalysis.Syntax.*

let model = compilation.GetSemanticModel(tree)
let ifStatement = tree.GetRoot().DescendantNodes()
    .OfType<IfStatementSyntax>()
    .First()

let operation = model.GetOperation(ifStatement)
```

`GetOperation` returns `null` when no operation exists for the supplied node.
Bound nodes are pulled from the binder cache, so the call does not trigger a new
binding pass.

### Caching

`SemanticModel.GetOperation` validates the syntax tree and observes cancellation
even for cached nodes. A successful query returns the same instance until
the corresponding binding is invalidated. If binding triggers another query
for the same node, the first published operation wins. A lookup returning
`null` can succeed later.

An argument may require binding its expression, and interpolation content
may require binding the enclosing string. In both cases the operation keeps
the requested syntax. Pattern queries can bind the nearest enclosing pattern
owner before looking up the original pattern again.

## Navigating the operation tree

Operations expose their children through the `ChildOperations` property and can be
traversed with the provided visitor base types:

```raven
import Raven.CodeAnalysis.Operations.*

class LoopCounter : OperationWalker {
    val Count: int { private set; } = 0

    override func VisitWhileLoop(operation: WhileLoopOperation) {
        Count += 1
        base.VisitWhileLoop(operation)
    }
}
```

The internal `OperationFactory.Create` returns the same `Operation?` contract
as `SemanticModel.GetOperation`. It selects the implementation for a bound node.
The base class computes children lazily and links them to their parent.
Visitors dispatch through the operation interfaces.

## Supported operation kinds

Beyond the foundational expression and statement nodes, the factory surfaces
semantic kinds for:

- Control flow: `Break`, `Continue`, `Goto`, `Labeled`, and `Try` statements as
  well as individual `CatchClause` nodes.
- Exception expressions: `TryExpression` for expression-based exception
  handling forms.
- Assignments: `Assignment` operations appear for both assignment expressions
  and statements, including pattern and discard assignments. Statement syntax
  nodes expose `AssignmentStatementSyntax.IsDiscard` so analyzers can spot `_ =
  expression` patterns.
- Indirection and access: `AddressOf`, `ArrayElement`, and `IndexerElement`
  expressions.
- Contextual references: `NamespaceExpression` and `SelfReference` to model
  namespace qualifiers and `self`/`this` usages.
- Local declarations surface as `VariableDeclarationOperation` nodes that
  expose each `VariableDeclaratorOperation`, including explicit initializers
  where present, so analyzers can understand declared locals without
  inspecting syntax.

## Current limitations

The initial implementation focuses on establishing the public surface. While
more control-flow and reference constructs now map to dedicated operation
kinds, several concepts—such as control flow regions and data flow analysis—are
not yet represented. Future work will flesh out specialized operation types,
improve child synthesis, and surface additional semantic annotations.

## Resolved binary operators and invocation receivers (2026-09-30)

`BinaryOperation` now exposes `OperatorKind`, `IsLifted`, `IsChecked`, and
`OperatorMethod`. `Raven.CodeAnalysis.Operations.BinaryOperatorKind` describes the
resolved base operation: Add, Subtract, Multiply, Divide, Remainder, comparisons,
bitwise/logical operations, shifts, or Concatenate. None denotes no ordinary binary
operator. It is not a flags enum; nullable lifting and checked arithmetic are separate
facts copied from binding. `OperatorMethod` is the selected method where that bound
binary representation carries one, otherwise null. These members expose existing
semantic decisions rather than reinterpreting source tokens or changing evaluation.

`CoalesceOperation` retains its existing inheritance from `BinaryOperation`, but
returns None, false/false and null for these ordinary binary facts. Consumers must use
its coalescing operation kind. User-defined operators may already bind as
`InvocationOperation`; consume their TargetMethod instead of requiring every operator
syntax to produce a BinaryOperation.

`InvocationOperation.Instance` now describes the bound runtime receiver. Static
calls return null. Instance calls return a cached receiver operation that participates
in child traversal and parent links. Previously it projected the invocation's callee
syntax and could return a method group, including for static calls. This correction
is useful for analyzers and alternate backends and does not alter binding or emitted IL.
Arguments retain their existing surface; this change does not claim complete normalized
argument/extension-receiver support.

The reference behavior is Roslyn's
[IInvocationOperation](https://learn.microsoft.com/en-us/dotnet/api/microsoft.codeanalysis.operations.iinvocationoperation?view=roslyn-dotnet-5.0.0)
(receiver versus static calls; documentation checked 2026-09-30). Raven keeps its own
operation shapes and does not claim exact Roslyn source compatibility. External
implementations of BinaryOperation must implement the new members. Ordinary consumers
can use the semantic properties without depending on internal bound-node types.

### Conditional access chains

`ConditionalAccessOperation.WhenNotNull` represents the complete access and
invocation chain before a parenthesis or non-access postfix boundary. Within a
nullable conditional branch, `ConditionalAccessInstanceOperation` represents
the already-evaluated, non-null receiver. It is implicit, has the unwrapped
receiver type, and has no children. It does not represent another evaluation of
`ConditionalAccessOperation.Receiver`. Nested conditional accesses have their
own instance and short-circuit boundary.

`MemberReferenceOperation.Instance` and its child operations retain the receiver
of an instance member, including the conditional instance and intervening calls
in an access chain. Static members have no instance. This lets operation walkers
see the complete branch without re-binding source syntax as an independent
expression.

# Compiler API

This document outlines the API of the Raven compiler, providing guidance on syntax analysis, semantic analysis, and code generation.

See the [post-port API design review](../architecture/post-port-design-review.md#compiler-api-design) for proposed changes and migration checks. The current API remains in effect.

For analyzer, source-generator, refactoring, and language-server hot paths, see
the [Compiler API performance guidance](performance.md).

For the staged adoption of `Optional`, `Result`, ad hoc unions, and nominal unions
in compiler APIs before a Raven source port, see
[Raven-native Compiler API result shapes and pre-bootstrap
adoption](result-shapes.md).

The examples are written in Raven and use `Raven.CodeAnalysis` directly. This
is the preferred form for Raven tools and macros. A C# host can call the same
.NET APIs; C# is shown only where a section specifically discusses that
integration boundary.

---

For restricted target reference sets, see [explicit-only metadata import](../metadata-import.md).

See [Diagnostic value contracts](diagnostics.md) for descriptor identity and
localizable string equality, hashing, and resource lookup.

## Workspace identity and versions

Use `SolutionId.CreateNew()`, `ProjectId.CreateNew(solutionId)` and
`DocumentId.CreateNew(projectId)` for new workspace items. Keep an item's
ID across edits. IDs are immutable values and include their parent identity.

Use `VersionStamp.Create()` for an initial version. Calls in one process
reserve increasing logical UTC ticks, even when the clock repeats or moves
backwards. For a subsequent edit, call `GetNewerVersion()` on the item's
latest stamp. It preserves the global tag and advances the local counter
when the clock has yet to advance. After 1,023 local increments it advances
the logical timestamp by one tick without waiting.

Compare stamps directly. Ordering uses the full timestamp, local counter
and global tag, in that order. Independent edits derived from the same
stamp can produce equal versions. Use the item ID for identity across
snapshots. The decimal display may exceed 64 bits and the hexadecimal
diagnostic display may exceed 16 digits. Treat both as diagnostic text.

A `ProjectReference` identifies its target by `ProjectId`. Two references
to the same ID compare equal and occupy one entry in a hash set.
`ProjectInfo` snapshots incoming collections and parse options. Its update
methods preserve the default namespace and reuse unchanged snapshots.
`WithParseOptions` snapshots the supplied options and advances each
document version so syntax trees can be parsed with those options.

A `DocumentInfo` represents one immutable document snapshot. Reusing the
same text instance, name or path retains the snapshot. A text edit can
reuse the previous syntax tree incrementally. A change to the name, path
or parse options invalidates the tree. Concurrent requests can parse in
parallel, but callers share the first tree published for that snapshot.
A parser returning no tree leaves the snapshot eligible for a later retry.

## Syntax Analysis

This section covers the basics of syntax analysis, including parsing source code, transforming syntax trees, and visualizing syntax hierarchies. For a structured tour of the public surface, see the [Syntax Tree API](syntax-tree.md).

### Parsing Source Code into a Syntax Tree

To parse source code into a syntax tree, use the following example:

```raven
let x: int = 2

if (x > 2) {
    return (6 + 2) * 2
} else {
    return foo.bar(2)
        .GetId(1, z + 2, "Foo")
}
```

Here’s how to parse the code:

```raven
import Raven.CodeAnalysis.Syntax.*

let syntaxTree = SyntaxTree.ParseText("...")
let root = syntaxTree.GetRoot() // CompilationUnitSyntax
```

### Converting a Syntax Tree Back to Source Code

To convert a syntax tree back to its source code:

```raven
let sourceCode = root.ToFullString()
```

The output will reproduce the original code:

```raven
let x: int = 2

if (x > 2) {
    return (6 + 2) * 2
} else {
    return foo.bar(2)
        .GetId(1, z + 2, "Foo")
}
```

### Visualizing the Syntax Hierarchy

You can print the syntax tree’s hierarchical structure to the console:

```raven
root.PrintSyntaxTree(PrinterOptions {
    IncludeNames = true
    IncludeTokens = true
    IncludeTrivia = true
    IncludeSpans = true
    IncludeLocations = true
    Colorize = true
})
```

#### Example Syntax Tree Output

For the following code:

```raven
import System.*

sayHello("Bob")

func sayHello(name: string?) -> () {
    if name is not null {
        Console.WriteLine("Hello, $name!")
    }
}
```

The syntax tree will look like:

```
CompilationUnit [0..147] (1,1) - (9,2)
├── ImportDirective [0..16] (1,1) - (1,16)
│   ├── ImportKeyword: import ImportKeyword [0..6] (1,1) - (1,7)
│   │   └── ␣ WhitespaceTrivia [6..7] (1,7) - (1,8)
│   ├── Name: QualifiedName [7..15] (1,8) - (1,16)
│   │   ├── Left: IdentifierName [7..13] (1,8) - (1,14)
│   │   │   └── Identifier: System IdentifierToken [7..13] (1,8) - (1,14)
│   │   ├── DotToken: . DotToken [13..14] (1,14) - (1,15)
│   │   └── Right: WildcardName [14..15] (1,15) - (1,16)
│   │       └── StartToken: * StarToken [14..15] (1,15) - (1,16)
│   └── TerminatorToken:  None [15..15] (1,16) - (1,16)
├── GlobalStatement [17..33] (3,1) - (4,1)
│   └── Statement: ExpressionStatement [17..33] (3,1) - (3,16)
│       ├── Expression: InvocationExpression [17..32] (3,1) - (3,16)
│       │   ├── Expression: IdentifierName [17..25] (3,1) - (3,9)
│       │   │   │   ┌── \n EndOfLineTrivia [16..17] (2,1) - (3,1)
│       │   │   └── Identifier: sayHello IdentifierToken [17..25] (3,1) - (3,9)
│       │   └── ArgumentList: ArgumentList [25..32] (3,9) - (3,16)
│       │       ├── OpenParenToken: ( OpenParenToken [25..26] (3,9) - (3,10)
│       │       ├── Argument [26..31] (3,10) - (3,15)
│       │       │   └── Expression: StringLiteralExpression [26..31] (3,10) - (3,15)
│       │       │       └── Token: "Bob" StringLiteralToken [26..31] (3,10) - (3,15)
│       │       └── CloseParenToken: ) CloseParenToken [31..32] (3,15) - (3,16)
│       └── TerminatorToken:  None [32..32] (3,16) - (3,16)
├── GlobalStatement [34..147] (5,1) - (9,2)
│   └── Statement: FunctionStatement [34..147] (5,1) - (9,2)
│       │   ┌── \n EndOfLineTrivia [33..34] (4,1) - (5,1)
│       ├── FuncKeyword: func FuncKeyword [34..38] (5,1) - (5,5)
│       │   └── ␣ WhitespaceTrivia [37..38] (5,4) - (5,5)
│       ├── Identifier: sayHello IdentifierToken [39..47] (5,6) - (5,14)
│       ├── ParameterList: ParameterList [47..62] (5,14) - (5,29)
│       │   ├── OpenParenToken: ( OpenParenToken [47..48] (5,14) - (5,15)
│       │   ├── Parameter [48..61] (5,15) - (5,28)
│       │   │   ├── Identifier: name IdentifierToken [48..52] (5,15) - (5,19)
│       │   │   └── TypeAnnotation: TypeAnnotationClause [52..61] (5,19) - (5,28)
│       │   │       ├── ColonToken: : ColonToken [52..53] (5,19) - (5,20)
│       │   │       │   └── ␣ WhitespaceTrivia [53..54] (5,20) - (5,21)
│       │   │       └── Type: NullableType [54..61] (5,21) - (5,28)
│       │   │           ├── ElementType: PredefinedType [54..60] (5,21) - (5,27)
│       │   │           │   └── Keyword: string StringKeyword [54..60] (5,21) - (5,27)
│       │   │           └── QuestionToken: ? QuestionToken [60..61] (5,27) - (5,28)
│       │   └── CloseParenToken: ) CloseParenToken [61..62] (5,28) - (5,29)
│       │       └── ␣ WhitespaceTrivia [62..63] (5,29) - (5,30)
│       ├── ReturnType: ArrowTypeClause [63..68] (5,30) - (5,35)
│       │   ├── ArrowToken: -> ArrowToken [63..65] (5,30) - (5,32)
│       │   │   └── ␣ WhitespaceTrivia [65..66] (5,32) - (5,33)
│       │   └── Type: UnitType [66..68] (5,33) - (5,35)
│       │       ├── OpenParenToken: ( OpenParenToken [66..67] (5,33) - (5,34)
│       │       └── CloseParenToken: ) CloseParenToken [67..68] (5,34) - (5,35)
│       │           └── ␣ WhitespaceTrivia [68..69] (5,35) - (5,36)
│       ├── Body: BlockStatement [69..147] (5,36) - (9,2)
│       │   ├── OpenBraceToken: { OpenBraceToken [69..70] (5,36) - (5,37)
│       │   ├── IfStatement [75..146] (6,5) - (8,6)
│       │   │   │   ┌── \n EndOfLineTrivia [70..71] (5,37) - (6,1)
│       │   │   │   ├── ␣␣␣␣ WhitespaceTrivia [71..75] (6,1) - (6,5)
│       │   │   ├── IfKeyword: if IfKeyword [75..77] (6,5) - (6,7)
│       │   │   │   └── ␣ WhitespaceTrivia [72..73] (6,2) - (6,3)
│       │   │   ├── Condition: IsPatternExpression [78..95] (6,8) - (6,25)
│       │   │   │   ├── Expression: IdentifierName [78..82] (6,8) - (6,12)
│       │   │   │   │   └── Identifier: name IdentifierToken [78..82] (6,8) - (6,12)
│       │   │   │   │       └── ␣ WhitespaceTrivia [82..83] (6,12) - (6,13)
│       │   │   │   ├── IsKeyword: is IsKeyword [83..85] (6,13) - (6,15)
│       │   │   │   │   └── ␣ WhitespaceTrivia [85..86] (6,15) - (6,16)
│       │   │   │   └── Pattern: NotPattern [86..95] (6,16) - (6,25)
│       │   │   │       ├── OperatorToken: not NotKeyword [86..89] (6,16) - (6,19)
│       │   │   │       │   └── ␣ WhitespaceTrivia [89..90] (6,19) - (6,20)
│       │   │   │       └── Pattern: DeclarationPattern [90..95] (6,20) - (6,25)
│       │   │   │           ├── Type: NullType [90..94] (6,20) - (6,24)
│       │   │   │           │   └── NullKeyword: null NullKeyword [90..94] (6,20) - (6,24)
│       │   │   │           │       └── ␣ WhitespaceTrivia [94..95] (6,24) - (6,25)
│       │   │   │           └── Designation: SingleVariableDesignation (Missing) [95..95] (6,25) - (6,25)
│       │   │   │               ├── BindingKeyword:  None [95..95] (6,25) - (6,25)
│       │   │   │               └── Identifier:  None (Missing) [95..95] (6,25) - (6,25)
│       │   │   ├── ThenStatement: BlockStatement [95..145] (6,25) - (8,6)
│       │   │   │   ├── OpenBraceToken: { OpenBraceToken [95..96] (6,25) - (6,26)
│       │   │   │   ├── ExpressionStatement [105..140] (7,9) - (7,43)
│       │   │   │   │   ├── Expression: InvocationExpression [105..139] (7,9) - (7,43)
│       │   │   │   │   │   ├── Expression: SimpleMemberAccessExpression [105..122] (7,9) - (7,26)
│       │   │   │   │   │   │   ├── Expression: IdentifierName [105..112] (7,9) - (7,16)
│       │   │   │   │   │   │   │   │   ┌── \n EndOfLineTrivia [96..97] (6,26) - (7,1)
│       │   │   │   │   │   │   │   │   ├── ␣␣␣␣␣␣␣␣ WhitespaceTrivia [97..105] (7,1) - (7,9)
│       │   │   │   │   │   │   │   └── Identifier: Console IdentifierToken [105..112] (7,9) - (7,16)
│       │   │   │   │   │   │   ├── OperatorToken: . DotToken [112..113] (7,16) - (7,17)
│       │   │   │   │   │   │   └── Name: IdentifierName [113..122] (7,17) - (7,26)
│       │   │   │   │   │   │       └── Identifier: WriteLine IdentifierToken [113..122] (7,17) - (7,26)
│       │   │   │   │   │   └── ArgumentList: ArgumentList [122..139] (7,26) - (7,43)
│       │   │   │   │   │       ├── OpenParenToken: ( OpenParenToken [122..123] (7,26) - (7,27)
│       │   │   │   │   │       ├── Argument [123..138] (7,27) - (7,42)
│       │   │   │   │   │       │   └── Expression: InterpolatedStringExpression [123..138] (7,27) - (7,42)
│       │   │   │   │   │       │       ├── StringStartToken: " StringStartToken [123..124] (7,27) - (7,28)
│       │   │   │   │   │       │       ├── InterpolatedStringText [124..131] (7,28) - (7,35)
│       │   │   │   │   │       │       │   └── Token: Hello,  StringLiteralToken [124..131] (7,28) - (7,35)
│       │   │   │   │   │       │       ├── Interpolation [131..136] (7,35) - (7,40)
│       │   │   │   │   │       │       │   ├── DollarToken: $ DollarToken [131..132] (7,35) - (7,36)
│       │   │   │   │   │       │       │   ├── OpenBraceToken:  OpenBraceToken (Missing) [132..132] (7,36) - (7,36)
│       │   │   │   │   │       │       │   ├── Expression: IdentifierName [132..136] (7,36) - (7,40)
│       │   │   │   │   │       │       │   │   └── Identifier: name IdentifierToken [132..136] (7,36) - (7,40)
│       │   │   │   │   │       │       │   └── CloseBraceToken:  CloseBraceToken (Missing) [136..136] (7,40) - (7,40)
│       │   │   │   │   │       │       ├── InterpolatedStringText [136..137] (7,40) - (7,41)
│       │   │   │   │   │       │       │   └── Token: ! StringLiteralToken [136..137] (7,40) - (7,41)
│       │   │   │   │   │       │       └── StringEndToken: " StringEndToken [137..138] (7,41) - (7,42)
│       │   │   │   │   │       └── CloseParenToken: ) CloseParenToken [138..139] (7,42) - (7,43)
│       │   │   │   │   └── TerminatorToken:  None [139..139] (7,43) - (7,43)
│       │   │   │   │   ┌── ␣␣␣␣ WhitespaceTrivia [140..144] (8,1) - (8,5)
│       │   │   │   └── CloseBraceToken: } CloseBraceToken [144..145] (8,5) - (8,6)
│       │   │   └── TerminatorToken:  None [145..145] (8,6) - (8,6)
│       │   └── CloseBraceToken: } CloseBraceToken [146..147] (9,1) - (9,2)
│       └── TerminatorToken:  None [147..147] (9,2) - (9,2)
└── EndOfFileToken:  EndOfFileToken [147..147] (9,2) - (9,2)
```

### Modifying a Syntax Tree

Syntax trees are immutable, so updating a `SyntaxNode` creates a new, detached node:

```raven
import System.Linq.*
import Raven.CodeAnalysis.Syntax.*
import Raven.CodeAnalysis.Syntax.SyntaxFactory.*

let sourceCode = """
    let x: int = "foo"
    """

let syntaxTree = SyntaxTree.ParseText(sourceCode)
let root = syntaxTree.GetRoot()
let oldNode = root.DescendantNodes()
    .OfType<VariableDeclaratorSyntax>()
    .First()
let newIdentifier = Identifier("Foo") {
    LeadingTrivia = oldNode.Identifier.LeadingTrivia
    TrailingTrivia = oldNode.Identifier.TrailingTrivia
}
let newNode = oldNode with { Identifier = newIdentifier }

let newCompilationUnit = root.ReplaceNode(oldNode, newNode)

let newTree = SyntaxTree.Create(newCompilationUnit)
```

### Formatting factory-built syntax

`SyntaxFactory` produces raw structured syntax. That is useful for analyzers,
rewriters, and code generation, but it also means the resulting text usually
needs explicit trivia or a formatting pass before it is readable.

For full normalization:

```raven
let prettyNode = rawNode.NormalizeWhitespace()
```

For targeted formatting, annotate the nodes you want formatted and use elastic
trivia where spacing/newlines should be computed by the formatter:

```raven
let updatedNode = rawNode.WithAdditionalAnnotations(Formatter.Annotation)
let prettyNode = Formatter.Format(updatedNode)
```

Use `SyntaxFactory.ElasticSpace`, `SyntaxFactory.ElasticLineFeed`, and related
helpers when constructing tokens or lists that should pick up formatter-managed
whitespace.

### Applying Changes from Source Text

You can update a tree directly from modified source text. The compiler efficiently reuses syntax nodes:

```raven
import System.Console.*
import Raven.CodeAnalysis.Syntax.*
import Raven.CodeAnalysis.Text.*

let sourceText = SourceText.From("""
    if foo {
        return 0
    }
    """)

let syntaxTree = SyntaxTree.ParseText(sourceText)

let changedSourceText = SourceText.From("""
    if foo {
        return 0
    } else if bar {
        return 1
    }
    """)

let updatedTree = syntaxTree.WithChangedText(changedSourceText)
let newRoot = updatedTree.GetRoot()
WriteLine(newRoot.ToFullString())
```

---

## Compilation

A `Compilation` encapsulates all components required for compiling, including syntax trees, nodes, semantic models, and symbols.

### Creating a compilation

`Compilation.Create`, `Compilation.CreateScriptCompilation` and
`WithAssemblyName` accept a nullable assembly name. A null, empty or
whitespace-only name becomes `"assembly"`.

The ordinary `Create` overloads without a references parameter start with no
references. Overloads taking an explicit reference array use the host core
assembly when the array is empty and no metadata import options are set.
Script submissions use the same fallback for omitted or empty references.
For a restricted reference set, choose [explicit metadata import](../metadata-import.md)
so that an empty set stays empty. The default target is .NET.

A script submission requires exactly one script or interactive tree. Additional
regular trees can supply helper declarations. For a submission chain, pass the
previous submission and optionally its emitted reference. Without an emitted
reference, the compiler uses a compilation reference. The chain retains the
nearest submission first after caller-supplied references and skips duplicate
references when adding predecessors.

### Semantic Analysis

Retrieve symbol information using the `Compilation` and `SemanticModel` classes. The [Semantic Analysis API](semantic-analysis.md) dives deeper into compilation construction, diagnostics, symbol binding, and the operations surface.

#### Example

For the code:

```raven
import System.*

let x: int = 2

Console.WriteLine(x)
```

Use the following example:

```raven
import System.Console.*
import System.Linq.*
import Raven.CodeAnalysis.*
import Raven.CodeAnalysis.Syntax.*

let syntaxTree = SyntaxTree.ParseText(sourceText)
let compilation = Compilation.Create(
    "MyAssembly",
    [syntaxTree],
    references,
    CompilationOptions(OutputKind.ConsoleApplication))

let semanticModel = compilation.GetSemanticModel(syntaxTree)
let variableDeclarator = syntaxTree.GetRoot()
    .DescendantNodes()
    .OfType<VariableDeclaratorSyntax>()
    .First()

let symbol = semanticModel.GetDeclaredSymbol(variableDeclarator) as LocalSymbol
WriteLine(symbol.Name)
```

Here `references` is the host's reference-assembly set for the selected target
framework. Normal `.rvnproj` builds obtain it from MSBuild; a direct
`Compilation` host supplies it explicitly.

### Completion API

The completion surface is available on both `Compilation` and `SemanticModel`:

```raven
let fromCompilation = compilation.GetCompletions(syntaxTree, position)
let fromSemanticModel = semanticModel.GetCompletions(position)
```

Each `CompletionItem` carries the display text, insertion text, and replacement span.

---

## Operations

The operations API provides a stable, syntax-agnostic view of semantics that mirrors Roslyn's `Operation` abstraction. See
[Operations API](operations.md) for an overview of the surface and how to retrieve operations from a `SemanticModel`.

---

## Code Generation

Once you have a valid compilation, you can emit code using the `Emit` method:

```raven
import System.Console.*
import System.IO.*
import Raven.CodeAnalysis.*
import Raven.CodeAnalysis.Syntax.*

let syntaxTree = SyntaxTree.ParseText(sourceText)
let compilation = Compilation.Create(
    "MyAssembly",
    [syntaxTree],
    references,
    CompilationOptions(OutputKind.ConsoleApplication))

use stream = File.OpenWrite("MyAssembly.dll")
let result = compilation.Emit(stream)

if result.Success {
    WriteLine("Build succeeded")
}

let diagnostics = result.Diagnostics
```

This emits the managed assembly to `MyAssembly.dll`. An application host also
needs the matching runtime configuration and dependencies; prefer the Raven
project system when producing a runnable application.

See [Runtime Contracts](../runtime-contracts.md) for target selection, unit representation,
validation layers and the compiler/integration documentation workflow.

## Runtime expression compilation (.NET only)

`RavenCompiler.Compile<TDelegate>` compiles an expression into a delegate of
the requested type. The `compile<TDelegate>!` macro uses this API at runtime. For example,
a C# host can compile a Raven lambda from trusted source.

```csharp
var expression = SyntaxFactory.ParseExpression("values => values[0]");
var first = RavenCompiler.Compile<Func<int[], int>>(expression);
```

The generated signature preserves array rank and places generic arguments on
the type that declares them. For example, `List<int>.Enumerator` retains both
the constructed list and the nested enumerator name.

Optional metadata references supplement the runtime references. Discovery
skips missing paths. If a discovered file or its parent directory disappears
before metadata import, the .NET loader omits that reference. A path also
supplied explicitly during discovery retains its position and must remain
available once accepted. Ordinary compilation references are still required.

Failed emission
throws `RavenCompilationException` with the full diagnostic collection in
`Diagnostics`. Successful compilation loads the assembly into the default
.NET load context.

## Nominal tuple display

`SymbolDisplayMiscellaneousOptions.ExpandedValueTuple` requests the underlying
nominal tuple type, including in generic arguments. Without this option, tuple
symbols and imported `System.ValueTuple` types retain their source-oriented
spelling. Tuple declaration hovers use the expanded form for the declaration
and its interface list; ordinary value displays retain tuple element names.

The optional [native neoCLR emission adapter](neoclr-emission.md) documents the
experimental compiler-owned API, explicit reference contracts, diagnostics and stream behavior.

### Internal function-expression services

`BoundFunctionExpression` consumes `FunctionExpressionServices` for conversion
classification and array-type construction. `Compilation` implements the contract
using its existing target-aware services. Delegate compatibility and recursive
substitution remain in the bound node; callers and public semantic APIs do not
need to select a different service path. The C# and Raven contracts match.

### Internal bound-node construction

`BoundNodeFactory` uses `BoundNodeTypeProvider` for unit, null and error type
identities. `Compilation` implements this internal contract through its existing
target-owned types. The factory's construction and convenience methods are shared
between C# and Raven; it does not own runtime type selection or binding policy.
Literal values are explicitly nullable, and static property assignments permit an
absent left operand. Their generated update signatures preserve these annotations.

### Internal bound-tree rewriting during bootstrap

The C# and Raven `BoundTreeRewriter` implementations use generated visitors from
the same bound-node models. Rewriting preserves the original node when its update
contract finds no changes; node-list traversal is lazy, while symbol lists are
materialized once and preserve null slots. Pattern/designator category dispatch
retains the original node when a specialized visitor returns null. Collection
comprehensions have a handwritten rewrite that compares all rewritten components
before rebuilding. These remain internal compiler APIs, not an analyzer or LSP
entry point. Both generators are maintained while the C# bootstrap is retained.

`ImplicitReturnRewriter` preserves block scope/disposal metadata when promoting
eligible trailing expressions and branches to explicit returns. Its candidate
query uses a nullable output with `NotNullWhen(true)`: failure clears the output,
and success supplies the existing trailing expression statement. The C# and Raven
implementations share this internal contract; the port does not alter implicit
return eligibility rules.

`ControlFlowOptimizer` shares the same internal rewrite contract in C# and Raven:
visit children first, then simplify known Boolean branches and jumps. Recognition
unwraps parentheses and identity conversions only; other conditions retain their
original control flow. Eliminated statements use empty blocks with no IL scope.
The port does not change Release pipeline ordering or target-specific policy.

`PatternOptimizer` is also maintained in both implementations. It removes discard
operands from conjunctions, double negation and unreachable alternatives after a
left discard. It deliberately retains `pattern or _`, preserving evaluation and
designator effects on the left. These are internal bound-tree transformations.

`BoundConstantPattern` retains separate literal-type and expression-backed
representations in both implementations. Its nullable properties describe which
representation is present; constant extraction and designator enumeration retain
the bootstrap behavior, including field/member constants and discarded bindings.

`BooleanExpressionOptimizer` depends on `OperatorTypeProvider` rather than the
whole compilation in both implementations. The contract supplies canonical types
for logical negation; selected-target type ownership remains in `Compilation`.
Rewriting visits children first, preserves user-defined binary operators, and
folds built-in Boolean literals without discarding required operand evaluation.
This does not change Release pipeline ordering or the default .NET target.

`UnreachableCodeOptimizer` is maintained in C# and Raven but remains outside the
Release optimization pipeline. Its block-local analysis follows explicit targets,
retains source labels as possible external entry points, and preserves block
scope/disposal metadata when removing statements. Label maps use reference
identity. This is not whole-method or resumable-state-machine reachability;
porting it does not authorize enabling it for ordinary compilation.

`TypeSymbolExtensions2.GetElementType` is maintained in C# and Raven. It accepts
a nullable type and returns the immediate element of an array, pointer, address,
or by-reference representation. Null and non-element types return null; nested
representations are unwrapped only once. Array and by-reference lookup uses the
existing type contracts rather than requiring a particular symbol implementation.

`ConditionalCallRewriter` is maintained in C# and Raven. It removes conditionally
omitted invocations before traversing their receivers or arguments, including the
receiver of a directly wrapping conditional-access expression. Retained calls use
the ordinary recursive rewriter. Lowering must apply this pass before control-flow
or async transformations can spill receiver/argument effects. Conditional-method
eligibility and caller-symbol decisions remain owned by binding.

`BranchOptimizer` is maintained in C# and Raven but remains outside the Release
pipeline until scope-exit disposal semantics are accounted for. It removes gotos
to immediately following labels and inverts conditional-branch-over-goto shapes.
Target matching uses label reference identity, conditions remain the same bound
expression, and reconstructed blocks retain scope/disposal metadata. The port
does not establish whole-method disposal safety or enable this optimization.

`BoundTreeOptimizer` obtains its context from the internal
`BoundTreeOptimizationProvider` contract on the containing assembly. The source
assembly forwards the Release setting and canonical operator types from its
compilation. Missing or disabled contexts leave the root untouched. Enabled
contexts run pattern, Boolean-expression and control-flow optimization in that
order. Branch and unreachable-code removal remain excluded. This compiler-owned
contract is not an analyzer/LSP API or a new target-specific optimization policy;
.NET remains the default.

Lowering trace entries, `ILoweringTraceSink` and `LoweringTraceLog` are maintained
in C# and Raven. The log remains an identity-bearing concurrent collector with
explicit sink dispatch; snapshots retain FIFO order and duplicates without
changing after subsequent writes. A disabled log records nothing.
`ExtensionInvocationLoweringTrace` is a sealed record class: equality uses normal
C# stored-member rules, including the existing `ImmutableArray` equality contract,
not deep sequence equality. Required symbol references and the caller's argument
array are preserved. Its positional primary constructor uses PascalCase parameter
names matching its properties, which now expose init-only setters. It supports
deconstruction and record copying in both implementations. The log also uses
primary construction in both languages; Raven's
`private val isEnabled` keeps the promoted member private.

Source documentation collection preserves declaration order and per-tree format
selection. Whitespace may separate collected documentation trivia; ordinary
comments stop collection. The internal `TryGetDocumentationComment` helpers
accept a nullable syntax node and return `false`, a null comment and an empty
trivia list when no documentation is available. C# and Raven share this contract.

Reflected attribute construction uses the internal `ReflectionAttributeTypeProvider`
contract for canonical metadata-name lookup and reflection `Type` resolution.
`ReflectionTypeLoader` owns that implementation. The factory does not access the
full compilation directly; C# and Raven translate reflected argument values into
their own `AttributeData`/`TypedConstant` representation. This is a .NET reflection
import boundary, not a public semantic-model API or a native neoCLR metadata API.

Reflected attributes associate their constructor by its declared metadata parameter
signature, never by argument count alone or by boxed argument runtime types. If no
signature resolves, the factory returns no attribute rather than attaching an
unrelated constructor. Enum-valued scalar, array and named arguments preserve
`TypedConstantKind.Enum` and their underlying stored value.

Conditional attribute analysis consumes the internal `MethodOverrideInfo` contract
when a method exposes a resolved override. Source method symbols provide their
existing resolved identity; methods without it retain virtual base-signature
lookup. This contract does not expose binder caches or change public symbol APIs.
C# and Raven preserve condition order, case-sensitive matching, and source-tree
preprocessor options for attribute omission.

Caller-information attribute validation uses the internal
`CallerInfoValidationServices` contract for canonical special types, standard
conversion classification and attributes already bound for usage validation.
Compilation retains these responsibilities. Source symbols supply bound attributes
without recursively re-entering full usage validation. The helper reports to a
`DiagnosticBag`; it does not require an attribute binder or expose public cache APIs.


Attribute usage validation uses the internal `AttributeValidationServices`
contract, extending caller-information services with canonical metadata lookup,
primary-constructor identity and namespace-container identity. Compilation owns
those source facts and source-bound attribute retrieval. `AttributeUsageHelper`
accepts a nullable diagnostic bag rather than a binder or semantic model; binding
and incremental ownership stay with the caller. The Raven translation preserves
the same target selection, inheritance, duplicate and conditional checks.


`SourceAttributeDeclarationFacts` owns syntax-based attribute-list selection and
owner filtering. SourceSymbol supplies an immutable `SourceAttributeDeclarationContext`
classifying namespace containers, source constructors, union cases, source
properties/events and field-only associated storage. The shared helper consumes
symbol interfaces; it does not bind declarations, access compilation state or
change incremental cache ownership. Its C# and Raven implementations preserve
assembly/module separation, primary constructor targeting, namespace-container
rules and backing-field targeting.


`SourceDeclarationServices` extends attribute validation with declaration resolution,
attribute binding, diagnostic publication, source classification and deferred
source-core state. SourceAssemblySymbol supplies its Compilation through
`SourceDeclarationServiceProvider`. Bound attributes carry their original
binder-owned diagnostic bag in `SourceAttributeBinding`; publication resolves the
owning semantic model within the same compilation snapshot. The public compiler
API is unchanged. SourceSymbol retains its bound/validated attribute caches,
documentation caches, declaration ordering and invalidation.

C# compatibility helpers that expose Compilation/SemanticModel to unported source
components remain in `SourceSymbol.Compilation.cs`. They delegate current-syntax
resolution to compilation and are not simulated by the Raven implementation.
The Raven source-symbol implementation depends on the service contracts instead.


### Macro parameter foundations

`MacroParameterDescriptor` is an immutable sealed record class in both compiler
sources. Equality includes all stored properties, using the default value's own
object equality; this does not impose deep equality on arbitrary macro values.
The internal constructor and getter-only public properties are preserved.
Explicit display overrides take precedence over inferred Raven type names.

`MacroParameterTypeDisplay` owns reflection-only type formatting independently
of macro discovery. `MacroFacts.GetParameterTypeDisplay` delegates to it.
`MacroExpressionTypeFacts` separates facade reflection from its Compilation
partial, which still resolves CLR constraints through the actual compilation.
The Raven reflection port does not substitute for that unported host dependency.
Nullable constraint outputs carry `NotNullWhen(true)` metadata in both sources;
Raven uses an explicit binding because conditional flow attributes do not narrow
Raven storage locations. Facade construction preserves the authored syntax and
semantic type and rejects types without the required compiler constructor.


`MacroParameterBinder` is ported in full. It validates positional arguments
before named arguments, rejects duplicates and unknown names using ordinal name
comparison, then checks missing required arguments. Failures retain diagnostics
RAVM032–RAVM037 and authored argument locations. Expression facades require an
implicit semantic conversion during validation; constructing the facade afterward
preserves its syntax and semantic type. Constant conversion retains nullable,
enum, invariant-culture and failure-result behavior. Semantic queries continue
through the existing MacroArgumentServices contract; the port does not simulate
Compilation or change default target policy.


`MacroAssemblyMetadata` reads CLI PE metadata without loading plugin assemblies
or executing their code. The C# and Raven implementations recognize the plugin
marker by its exact namespace and type name for both referenced and locally
defined attribute constructors. Assembly identity requires an assembly manifest;
a netmodule can still expose assembly references. Malformed, inaccessible or
missing files return false/null/empty results as appropriate, and readers dispose
their streams on success, failure and early return. This is CLI discovery support,
not a claim of native neoCLR metadata support.


Macro declaration attributes (`RavenCompilerPluginAttribute`, `LocalMacroAttribute`,
`MacroAliasAttribute`, `MacroCarrierAttribute`) are available in the Raven port
with matching CLR usage metadata, constructor validation, defaults and getters.
They remain ordinary attribute classes. Raven's ordinary classes emit as sealed;
the explicit Raven `sealed` modifier instead denotes an abstract closed hierarchy.

`MacroDefinitionDescriptor` is a record class in both sources. Equality includes
all stored fields: the macro definition uses its own equality and the parameter
array retains ImmutableArray equality, not an imposed deep comparison. The
internal constructor, getter-only API and derived HasTokenBody rule are preserved.


`MacroSignatureHelp` and `MacroSignatureParameter` are immutable record classes
in both compiler sources. Their internal constructors and getter-only properties
remain unchanged. Equality follows stored field equality, including a default
value object's own equality and ImmutableArray equality for parameter arrays.
The snapshot does not clamp ActiveParameter or normalize default arrays to empty;
those remain the signature-help producer's responsibility. Display strings and
explicit default-value display text are preserved verbatim. The host-dependent
MacroSignatureHelpService is still outstanding in the Raven port.


`LocalMacroSyntaxClassifier` is translated in full, including its partition
record. Classification remains lexical: marker attributes and macro-interface
names identify candidates without loading an executor or binding the source.
The Raven name table uses those literal interface names; semantic executor types
are not required for syntax partitioning. Assembly plugin markers select the
whole tree, while mixed files select macro declarations and transitively referenced
top-level function helpers. Projections mask text without changing its length or
newlines, preserve namespace envelopes, and reparse with equivalent options and
the original file path. Position queries retain half-open declaration boundaries.

When macro signature checking reports errors, recovery can mask individual
`macro` declarations or types implementing `IMacroDefinition` or
`IMacroExecutor` that qualify as local providers. It matches diagnostics
by syntax tree identity and full declaration span. If an error has no
such owner, or no usable macro remains, the compiler skips the partial
build. A retained sibling must still compile without the masked code.


`AttachedMacroContext` separates syntax/argument behavior from its compiler-host
adapter. Its public C# constructor, Compilation/SemanticModel properties and null
validation order are preserved. The constructor delegates through real semantic
services; argument type and conversion queries still use the supplied model.
The internal constructor accepts MacroArgumentServices so the Raven core can
retain authored syntax, target/current declarations, cancellation and diagnostic
locations without a simulated compiler host. Host properties are only meaningful
for host-backed contexts and throw for internal service-only instances. The Raven
Compilation/SemanticModel partial remains outstanding. The context remains an
inheritable class because it owns mutable diagnostic state inherited from MacroContext.


`FreestandingMacroContext` follows the same core/host separation as the attached
context. Its three public C# constructors and internal invocation constructor
remain available and retain the supplied Compilation/SemanticModel. Both context
families share SemanticModelMacroArgumentServices; it delegates type resolution
and conversions to the original argument services, without forcing semantic
queries during construction. The Raven core projects expression, member and
declaration invocations, preserves argument order and cancellation, reports
source-based diagnostics and records relative file reads. Dependency getters
return immutable snapshots; later reads or additions do not mutate earlier ones.
The Raven host partial remains pending the Compilation/SemanticModel port.


`IMacroExecutor` and `MacroExecutionContext` are ported with the existing erased
execution contract. Default interface metadata is read from the concrete executor
type. Named argument lookup uses ordinal name comparison and takes precedence;
positional lookup counts only unnamed arguments. Missing optional arguments use
the supplied default, while missing required arguments and failed conversions
retain their exceptions. Nullable generic results, widening conversions and
source/context casts preserve the C# behavior. The execution context retains
identity as an invocation scope referring to mutable context and diagnostic
services; its argument wrappers remain immutable value objects. Default type
argument arrays normalize to empty, while argument ordinals retain authored order.


`MethodMacroFacts` is ported in full. Discovery selects exactly one public,
instance, declared-only, non-generic Expand method and excludes explicit
IMacroExecutor implementations. Application kind, syntax-target categories and
injected versus invocation parameter sources retain their original precedence.
Invocation ordinals advance only for value/syntax arguments; declaration ordinals
retain reflection order. Required/default-value metadata and Raven-facing type
names are preserved through MacroParameterTypeDisplay. TryGetExpandMethod clears
its nullable output on failure and emits NotNullWhen(true) in both sources.

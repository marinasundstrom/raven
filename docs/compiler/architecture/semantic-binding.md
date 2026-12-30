# Semantic binding

Semantic binding is the process of identifying meaningful parts in your program.

This article is covering the following concepts:

* Binders
* Bound tree

## Binders

A `Binder` is a specialized class responsible for resolving symbols in a particular scope. It binds syntax to symbols.

Binders are an implementation detail of the `SemanticModel`, which is responsible for the overall semantic analysis of a syntax tree - resulting in Bound Nodes, a so called Bound Tree.

Due to their chained nature, they can ask a parent binder for a symbol if they cannot find it in their own scope. This allows for a hierarchical resolution of symbols

Binders are chained together so that each scope can fall back to its parent. The compiler creates them lazily as semantic analysis walks the syntax tree. The table below lists the main binder kinds, their responsibilities, and when they come into play.

| Binder | Responsibility | Created When | Parent |
| --- | --- | --- | --- |
| `GlobalBinder` | Root binder for the entire compilation and entry point for symbol lookup. | Once per compilation. | – |
| `NamespaceBinder` | Tracks the current namespace and collects declared types. | Entering a namespace declaration or the global namespace. | `GlobalBinder` or another `NamespaceBinder` |
| `ImportBinder` | Applies `import` directives and alias declarations for one lexical import scope. | After a `NamespaceBinder` is created for a compilation unit or namespace declaration that has imports or aliases. | `NamespaceBinder` |
| `CompilationUnitBinder` | Associates a syntax tree with its `SemanticModel`. | For each compilation unit. | `ImportBinder` |
| `TopLevelBinder` | Binds global statements and synthesizes the entry point. | When a file contains top‑level statements. | `ImportBinder` |
| `TypeDeclarationBinder` | Base binder for type declarations, establishing member scope. | For each type (class, enum, etc.). | `ImportBinder` or containing `TypeDeclarationBinder` |
| `TypeMemberBinder` | Base binder for members declared in a type. | When binding a member. | `TypeDeclarationBinder` |
| `MethodBinder` | Provides parameter symbols and method context. | Entering a method or function declaration. | `TypeMemberBinder` |
| `MethodBodyBinder` | Binds statements and locals inside a method body. | When binding a method's block. | `MethodBinder` |
| `BlockBinder` | Represents a block scope. | Encountering a `{}` block. | `MethodBinder` or another `BlockBinder` |
| `LocalScopeBinder` | Tracks nested scopes such as `if`, `while`, or `for` statements. | Entering a nested statement scope. | `BlockBinder` |
| `LambdaBinder` | Binds lambda expressions. | Encountering a lambda expression. | `BlockBinder` or `MethodBinder` |
| `FunctionBinder` | Binds function declarations inside other functions. | Encountering a function. | `BlockBinder` |

### Indexed type lookup and signature binding

Indexed source-type lookup declares the requested type without binding all member
signatures in its file. Resolving a parameter type must not recursively bind a
derived override while its base method still has a temporary signature.
Member lookup and override resolution request the required signatures through
the semantic model instead. Qualified expression lookup completes signatures for
the selected source type before constructor or static-member selection, preserving
source ownership when a bootstrap reference contains the same metadata name. This preserves partial generic override binding
across syntax-tree orders and whether diagnostics or declared-symbol queries
run first. The rule belongs to shared binding, before target-specific emission.

Document-only semantic queries still declare the exact requested source member
while broad namespace completion is suppressed. They complete only the owning
document declarations, rather than forcing compilation-wide declaration passes.

### Typical order
From the outermost scope inward, binders typically appear in the following order:

`GlobalBinder → NamespaceBinder → ImportBinder → CompilationUnitBinder → [TopLevelBinder] → TypeDeclarationBinder → MethodBinder → MethodBodyBinder → BlockBinder → LocalScopeBinder`

### Compilation-unit imports and aliases

`SemanticModel.BindCompilationUnit` builds an import scope for a file.
Global imports precede file imports and file-scoped namespace imports.
Aliases from generated prelude files are applied first, so local aliases
can replace them. The semantic model caches the compilation-unit binder
before binding member signatures. This lets a query that re-enters the
same file reuse the scope while registration is in progress.

A namespace import can also supply a type of the same name for static
member lookup. Once source declarations are registered, the compilation
reuses that receiver lookup by ordinal namespace name, including misses.
Early lookups and lookups with declaration completion suppressed bypass
the cache. The binder still checks for a union associated with the resolved
type on each use.

`ImportTargetResolver` shares lookup logic with `BinderFactory` for nested
namespaces. The lookup scope records which rules apply.

| Scope | Lookup behavior |
| --- | --- |
| Namespace | Check indexed source types before provisional metadata. Respect the compilation's current declaration-completion suppression. |
| Compilation unit | Check metadata and scoped names, then walk namespace and type members. Prefer namespaces for intermediate path segments. |
| Incremental compilation unit | Use metadata-reference lookup without forcing source member completion. Retry deferred imports after source declaration shells become available. |

The file binder retries unresolved aliases once and reports unresolved
targets at the directive. This allows aliases to refer to source declarations
that were unavailable during the first pass.

### Visualizing binder hierarchy
For debugging, a semantic model instance can print the active binder chain with `semanticModel.PrintBinderTree();`.
The method produces a textual tree that shows how binders are nested for the current syntax tree.

## Bound tree

Binders turn syntax into bound nodes that describe what a program means.
A bound expression can carry a type, a resolved symbol and child expressions.
The code generator uses the bound tree to emit code.

### Querying bound nodes

The internal `SemanticModel.GetBoundNode` query defaults to
`BoundTreeView.Original`. It can bind a surrounding expression to recover
context such as the target type of a lambda. A query for an expanded macro
can map the replacement back to the authored syntax.

`BoundTreeView.Lowered` requests the result of lowering and uses a separate
cache. An original node can serve as input to lowering. Only the lowering
result belongs in the lowered cache, even when the pass returns its input
unchanged. Query order must preserve both views. A single-node query rejects
`BoundTreeView.Both` because it returns one node.

### Match binding split

Pattern matching uses separate bound nodes for expression and statement forms:

* `BindMatchExpression` produces `BoundMatchExpression` for value-producing
  contexts.
* `BindMatchStatement` produces `BoundMatchStatement` for statement control-flow
  contexts.

Both paths share arm binding, pattern validation, and exhaustiveness checks so
diagnostics stay consistent between forms.

## Bound tree walkers

Analyses that operate on bound nodes use `BoundTreeWalker`, a base class that provides
virtual `Visit*` methods for the bound expressions and statements.  Subclasses can
override these methods to traverse or gather information without modifying the bound
tree.

### Return type inference

`ReturnTypeCollector` is a specialized `BoundTreeWalker` used by the binder to infer
return types for blocks and lambdas when no explicit return type is declared. It
collects the types from all explicit `return` statements and the outer body tail
expression (when present). Expression statements inside nested statement blocks do
not contribute implicit return types for the enclosing member. The collected types
are normalized before inference completes: nested unions flatten, literal members
collapse into their underlying type when a broader branch is present, and a `null`
branch paired with a single non-nullable type becomes that type's nullable form.
When multiple distinct types remain, the collector produces a union; otherwise the
single type is returned. The inferred (and normalized) result is used as the
default type when assigning the result to a declaration without an explicit annotation.

### Constructor arguments and speculative binding

When a call contains a function expression with explicit parameters, the
binder can check whether an existing constructor accepts it before trying
a same-named generic type. Other constructor calls skip this check.

Overload selection can succeed even when a nested argument conversion fails.
The method invocation cache therefore skips lookups and writes while the
binder suppresses diagnostics. Binding the selected call must report any
errors in its arguments.

For example, if `Take` requires a non-nullable string, `Box(Take(input))`
must report a nullable `input` at the inner call. An applicable `Box`
constructor cannot make that conversion valid.

### Method groups and unrelated overload parameters

Method groups carry a placeholder error type before conversion. Overload applicability
must not use error-recovery identity conversions from that placeholder to admit
unrelated parameters. Delegate targets retain signature compatibility checking;
other named targets use the group's natural function type for ordinary conversion
classification. For example, function arguments select a comparer/hash constructor
over an iterable/comparer constructor. Natural function-to-Object conversion remains
available. This is shared .NET binding behavior; no Runtime Contract setting or
metadata encoding changes.

Validation: the overload-resolution feature suite passes 415 tests, plus 69 focused
semantic/codegen tests. The pre-fix suite reproduced only the two new constructor
regressions (413 existing checks passed).
